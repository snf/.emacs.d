#!/usr/bin/env python3
"""Offline unit tests for scripts/cargo_worktree_wrap.py."""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
import cargo_worktree_wrap as wrap


def _git(cwd: Path, *args: str) -> str:
    env = {
        k: v
        for k, v in os.environ.items()
        if not k.startswith("GIT_")
    }
    return subprocess.check_output(
        ["git", *args], cwd=cwd, env=env, text=True
    ).strip()


class CargoWorktreeWrapTests(unittest.TestCase):
    def test_parse_cargo_invocation(self):
        p = wrap.parse_cargo_invocation(["test", "-p", "across_relay", "--lib"])
        self.assertEqual(p["subcmd"], "test")
        self.assertFalse(p["has_help_or_version"])
        self.assertFalse(p["has_explicit_target_dir"])

        p2 = wrap.parse_cargo_invocation(["+1.93", "--config", "a=1", "fmt", "--check"])
        self.assertEqual(p2["subcmd"], "fmt")

        p3 = wrap.parse_cargo_invocation(["build", "--target-dir=/tmp/custom"])
        self.assertTrue(p3["has_explicit_target_dir"])

        p4 = wrap.parse_cargo_invocation(["test", "--lib", "--", "--help"])
        self.assertFalse(p4["has_help_or_version"])

        p5 = wrap.parse_cargo_invocation(["test", "--help"])
        self.assertTrue(p5["has_help_or_version"])

    def test_should_manage_target_dir(self):
        self.assertTrue(wrap.should_manage_target_dir({}, False))
        self.assertTrue(
            wrap.should_manage_target_dir({"CARGO_TARGET_DIR": "/tmp/cargo_build"}, False)
        )
        self.assertFalse(
            wrap.should_manage_target_dir({"CARGO_TARGET_DIR": "/tmp/custom_dir"}, False)
        )
        self.assertFalse(
            wrap.should_manage_target_dir({"CARGO_TARGET_DIR": "/tmp/cargo_build"}, True)
        )

    def test_find_workspace_root_prefers_topmost_workspace(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "Cargo.toml").write_text('[workspace]\nmembers = ["sub"]\n')
            sub = root / "sub" / "src"
            sub.mkdir(parents=True)
            (root / "sub" / "Cargo.toml").write_text('[package]\nname = "sub"\nversion = "0.1.0"\n')
            self.assertEqual(wrap.find_workspace_root(sub), root.resolve())

    def test_seed_reflink_and_mtime_sync_safety(self):
        """Verify CoW seeding syncs ONLY clean git-identical files and NEVER touches modified or diverged files."""
        with tempfile.TemporaryDirectory(dir="/tmp") as td:
            base = Path(td)
            wt1 = base / "wt1"
            wt2 = base / "wt2"
            wt_base = base / "wt_targets"
            wt1.mkdir()

            _git(wt1, "init", "-q")
            (wt1 / "Cargo.toml").write_text('[workspace]\nmembers = ["a", "b"]\n')
            (wt1 / "a" / "src").mkdir(parents=True)
            (wt1 / "b" / "src").mkdir(parents=True)
            (wt1 / "a" / "src" / "lib.rs").write_text("pub fn a() -> i32 { 1 }\n")
            (wt1 / "b" / "src" / "lib.rs").write_text("pub fn b() -> i32 { 2 }\n")
            _git(wt1, "add", ".")
            _git(
                wt1,
                "-c", "user.name=Test",
                "-c", "user.email=test@example.invalid",
                "-c", "commit.gpgsign=false",
                "commit", "-q", "-m", "init",
            )

            # Create a fake compiled target dir for wt1 and refresh the golden seed.
            t1 = wrap.worktree_target_dir(wt1, base_dir=wt_base)
            (t1 / "debug" / "deps").mkdir(parents=True)
            (t1 / "debug" / "deps" / "libfoo.rlib").write_bytes(b"fake-rlib-bytes")
            (t1 / ".cargo-lock").write_text("lock")

            git_common = wrap.find_git_common_dir(wt1)
            self.assertIsNotNone(git_common)
            ok = wrap.refresh_seed(wt1, t1, git_common, base_dir=wt_base)
            self.assertTrue(ok, "expected XFS reflink refresh_seed to succeed in /tmp")

            wt1_a_mtime = (wt1 / "a" / "src" / "lib.rs").stat().st_mtime_ns
            wt1_b_mtime = (wt1 / "b" / "src" / "lib.rs").stat().st_mtime_ns

            # Create wt2 AFTER seed with newer mtimes; commit a change to b, leave a identical,
            # and make an uncommitted dirty edit to Cargo.toml.
            time.sleep(0.05)
            _git(wt1, "worktree", "add", "-q", "-b", "branch-wt2", str(wt2), "HEAD")
            (wt2 / "b" / "src" / "lib.rs").write_text("pub fn b() -> i32 { 99 }\n")
            _git(wt2, "add", "b/src/lib.rs")
            _git(
                wt2,
                "-c", "user.name=Test",
                "-c", "user.email=test@example.invalid",
                "-c", "commit.gpgsign=false",
                "commit", "-q", "-m", "edit b",
            )
            (wt2 / "Cargo.toml").write_text('[workspace]\nmembers = ["a", "b"]\n# dirty\n')

            wt2_b_mtime_before = (wt2 / "b" / "src" / "lib.rs").stat().st_mtime_ns
            wt2_toml_mtime_before = (wt2 / "Cargo.toml").stat().st_mtime_ns

            t2 = wrap.worktree_target_dir(wt2, base_dir=wt_base)
            seeded, synced = wrap.seed_worktree_target(
                wt2, t2, git_common, base_dir=wt_base, quiet=True
            )
            self.assertTrue(seeded)
            self.assertGreaterEqual(synced, 1)
            # Lock file must be stripped from cloned target dir.
            self.assertFalse((t2 / ".cargo-lock").exists())
            self.assertTrue((t2 / "debug" / "deps" / "libfoo.rlib").is_file())
            # Unchanged file a/src/lib.rs MUST have its mtime aligned to seed!
            self.assertEqual((wt2 / "a" / "src" / "lib.rs").stat().st_mtime_ns, wt1_a_mtime)
            # Branch-diverged file b/src/lib.rs MUST keep its newer mtime!
            self.assertEqual((wt2 / "b" / "src" / "lib.rs").stat().st_mtime_ns, wt2_b_mtime_before)
            self.assertGreater(wt2_b_mtime_before, wt1_b_mtime)
            # Uncommitted dirty Cargo.toml MUST keep its newer mtime!
            self.assertEqual((wt2 / "Cargo.toml").stat().st_mtime_ns, wt2_toml_mtime_before)

    def test_memory_aware_queue_throttles_to_one_slot_under_low_ram(self):
        with tempfile.TemporaryDirectory(dir="/tmp") as td:
            qdir = Path(td)
            # Hold slot 0
            fd0, idx0 = wrap.acquire_queue_slot(
                qdir, max_slots=2, slot2_min_avail_mb=10240, cwd=qdir, quiet=True,
                mem_reader=lambda: 16000,
            )
            self.assertEqual(idx0, 0)

            # With ample RAM (16000 >= 10240), second acquirer immediately gets slot 1.
            fd1, idx1 = wrap.acquire_queue_slot(
                qdir, max_slots=2, slot2_min_avail_mb=10240, cwd=qdir, quiet=True,
                mem_reader=lambda: 16000,
            )
            self.assertEqual(idx1, 1)
            os.close(fd1)

            # Under low RAM (6000 < 10240), second acquirer must WAIT for slot 0!
            acquired = []
            def worker():
                fd, idx = wrap.acquire_queue_slot(
                    qdir, max_slots=2, slot2_min_avail_mb=10240, cwd=qdir, quiet=True,
                    mem_reader=lambda: 6000,
                )
                acquired.append((fd, idx))

            t = threading.Thread(target=worker)
            t.start()
            time.sleep(0.35)
            self.assertEqual(acquired, [], "must block when MemAvailable < threshold and slot 0 is held")
            os.close(fd0)
            t.join(timeout=2.0)
            self.assertEqual(len(acquired), 1)
            self.assertEqual(acquired[0][1], 0)
            os.close(acquired[0][0])


if __name__ == "__main__":
    unittest.main()
