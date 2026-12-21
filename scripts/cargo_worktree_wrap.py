#!/usr/bin/env python3
"""Per-worktree XFS CoW target seeding, mtime sync, and memory-safe Cargo queue.

Can be invoked in two modes:
  1. As a transparent `cargo` wrapper (argv[0] ends with "cargo"):
     - Assigns an isolated per-worktree CARGO_TARGET_DIR when CARGO_TARGET_DIR is
       unset or points to the legacy shared dir (/tmp/cargo_build).
     - On first build of a worktree, atomically seeds its target dir from the
       repo's golden seed via XFS Copy-on-Write (`cp -a --reflink=always`) and
       aligns mtimes of git-identical, clean tracked files so Cargo reuses 100%
       of third-party deps plus unchanged workspace crates (e.g. `voltron`).
     - Serializes concurrent Cargo builds through a memory-aware global flock
       queue (default max 2 slots; automatically throttles to 1 slot when
       MemAvailable < 10 GiB) to prevent multi-agent OOMs.
  2. As `cargo-seed <status|refresh|sync-mtimes|prune>` for managing the golden
     seed and pruning stale per-worktree target directories.
"""

from __future__ import annotations

import argparse
import fcntl
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import time
from pathlib import Path
from typing import Iterable

DEFAULT_LEGACY_TARGET_DIR = "/tmp/cargo_build"
DEFAULT_WT_BASE_DIR = "/tmp/cargo_wt"
DEFAULT_QUEUE_DIR = "/tmp/cargo_queue"
DEFAULT_MAX_CONCURRENT = 2
DEFAULT_SLOT2_MIN_AVAIL_MB = 10240  # 10 GiB

# Subcommands that do not compile or do not benefit from queuing/seeding.
PASSTHROUGH_SUBCOMMANDS = frozenset(
    {
        "add",
        "fetch",
        "fmt",
        "generate-lockfile",
        "help",
        "init",
        "install",
        "locate-project",
        "login",
        "logout",
        "metadata",
        "new",
        "owner",
        "pkgid",
        "read-manifest",
        "remove",
        "search",
        "tree",
        "uninstall",
        "update",
        "vendor",
        "verify-project",
        "version",
        "yank",
    }
)

# Subcommands that populate a usable debug target dir suitable for auto-seeding.
SEED_PROMOTE_SUBCOMMANDS = frozenset(
    {
        "b",
        "build",
        "build-relay",
        "c",
        "check",
        "check-relay",
        "clippy",
        "t",
        "test",
        "test-no-doc",
        "test-relay",
    }
)

# Global cargo flags that consume the next argument before the subcommand.
CARGO_FLAGS_WITH_VALUE = frozenset(
    {
        "-C",
        "-Z",
        "--color",
        "--config",
        "--explain",
        "--manifest-path",
        "--target-dir",
    }
)


def _env_path(name: str, default: str) -> Path:
    return Path(os.environ.get(name) or default)


def _sha256_short(text: str, length: int = 10) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()[:length]


def _sanitize_name(name: str) -> str:
    cleaned = re.sub(r"[^A-Za-z0-9._-]+", "_", name).strip("._-")
    return cleaned or "workspace"


def find_real_cargo(self_path: Path | None = None) -> str:
    override = os.environ.get("CARGO_REAL_BIN")
    if override and os.path.isfile(override) and os.access(override, os.X_OK):
        return override

    self_resolved = (self_path or Path(__file__)).resolve()
    candidates: list[Path] = []
    for entry in os.environ.get("PATH", "").split(os.pathsep):
        if not entry:
            continue
        cand = Path(entry) / "cargo"
        if cand.is_file() and os.access(cand, os.X_OK):
            candidates.append(cand)
    candidates.append(Path("/usr/local/cargo/bin/cargo"))

    for cand in candidates:
        try:
            resolved = cand.resolve()
        except OSError:
            continue
        if resolved == self_resolved:
            continue
        # Skip thin shell shims pointing to this script.
        try:
            if resolved.stat().st_size < 4096:
                head = resolved.read_bytes()
                if b"cargo_worktree_wrap" in head or b"cargo-worktree-wrap" in head:
                    continue
        except OSError:
            pass
        return str(cand)

    raise RuntimeError("Unable to locate real cargo binary (set CARGO_REAL_BIN)")


def parse_cargo_invocation(argv: list[str]) -> dict[str, object]:
    """Extract subcommand, quiet/help flags, explicit --target-dir, and cwd hints."""
    subcmd: str | None = None
    has_help_or_version = False
    has_explicit_target_dir = False
    is_quiet = False
    chdir_hint: str | None = None
    manifest_hint: str | None = None

    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "--":
            break
        if arg in ("-h", "--help", "-V", "--version", "--list"):
            has_help_or_version = True
        elif arg in ("-q", "--quiet") or arg.startswith("--message-format=json"):
            is_quiet = True
        elif arg == "--target-dir":
            has_explicit_target_dir = True
            i += 2
            continue
        elif arg.startswith("--target-dir="):
            has_explicit_target_dir = True
        elif arg == "-C" and i + 1 < n:
            chdir_hint = argv[i + 1]
            i += 2
            continue
        elif arg == "--manifest-path" and i + 1 < n:
            manifest_hint = argv[i + 1]
            i += 2
            continue
        elif arg.startswith("--manifest-path="):
            manifest_hint = arg.split("=", 1)[1]

        if subcmd is None:
            if arg.startswith("+"):
                i += 1
                continue
            if arg in CARGO_FLAGS_WITH_VALUE and i + 1 < n:
                i += 2
                continue
            if arg.startswith("-"):
                i += 1
                continue
            subcmd = arg
        i += 1

    return {
        "subcmd": subcmd,
        "has_help_or_version": has_help_or_version,
        "has_explicit_target_dir": has_explicit_target_dir,
        "is_quiet": is_quiet,
        "chdir_hint": chdir_hint,
        "manifest_hint": manifest_hint,
    }


def find_workspace_root(start_dir: Path) -> Path | None:
    """Find the Cargo workspace root (topmost Cargo.toml with [workspace], else nearest)."""
    cur = start_dir.resolve()
    if cur.is_file():
        cur = cur.parent

    nearest_manifest: Path | None = None
    workspace_root: Path | None = None
    for parent in (cur, *cur.parents):
        toml = parent / "Cargo.toml"
        if toml.is_file():
            if nearest_manifest is None:
                nearest_manifest = parent
            try:
                content = toml.read_text(encoding="utf-8", errors="ignore")
            except OSError:
                continue
            if re.search(r"(?m)^\s*\[workspace\]", content):
                workspace_root = parent
    return workspace_root or nearest_manifest


def _git_output(cwd: Path, args: list[str]) -> bytes | None:
    try:
        proc = subprocess.run(
            ["git", "-C", str(cwd), *args],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            check=True,
        )
        return proc.stdout
    except (OSError, subprocess.CalledProcessError):
        return None


def find_git_common_dir(ws_root: Path) -> Path | None:
    out = _git_output(ws_root, ["rev-parse", "--git-common-dir"])
    if out is None:
        return None
    raw = out.decode("utf-8", errors="replace").strip()
    if not raw:
        return None
    p = Path(raw)
    if not p.is_absolute():
        p = (ws_root / p).resolve()
    else:
        p = p.resolve()
    return p


def should_manage_target_dir(
    env: dict[str, str], has_explicit_target_dir: bool
) -> bool:
    if has_explicit_target_dir:
        return False
    current = env.get("CARGO_TARGET_DIR", "").strip()
    if not current:
        return True
    legacy = os.environ.get("CARGO_LEGACY_TARGET_DIR", DEFAULT_LEGACY_TARGET_DIR)
    try:
        return Path(current).resolve() == Path(legacy).resolve()
    except OSError:
        return current == legacy


def worktree_target_dir(ws_root: Path, base_dir: Path | None = None) -> Path:
    base = base_dir or _env_path("CARGO_WT_BASE_DIR", DEFAULT_WT_BASE_DIR)
    resolved = ws_root.resolve()
    key = f"{_sanitize_name(resolved.name)}-{_sha256_short(str(resolved))}"
    return base / key


def seed_paths(git_common_dir: Path, base_dir: Path | None = None) -> tuple[Path, Path, Path]:
    base = base_dir or _env_path("CARGO_WT_BASE_DIR", DEFAULT_WT_BASE_DIR)
    seeds_dir = base / "_seeds"
    key = _sha256_short(str(git_common_dir.resolve()))
    seed_dir = seeds_dir / key
    meta_path = seeds_dir / f"{key}.json"
    lock_path = seeds_dir / f"{key}.lock"
    return seed_dir, meta_path, lock_path


def collect_git_head_blobs(ws_root: Path) -> dict[str, str]:
    """Return {rel_path: blob_oid} for all tracked files at HEAD."""
    out = _git_output(ws_root, ["ls-tree", "-r", "-z", "HEAD"])
    if not out:
        return {}
    blobs: dict[str, str] = {}
    for entry in out.split(b"\0"):
        if not entry:
            continue
        tab = entry.find(b"\t")
        if tab < 0:
            continue
        header = entry[:tab].decode("ascii", errors="ignore").split()
        if len(header) < 3 or header[1] != "blob":
            continue
        rel = entry[tab + 1 :].decode("utf-8", errors="surrogateescape")
        blobs[rel] = header[2]
    return blobs


def collect_git_dirty_paths(ws_root: Path) -> set[str]:
    """Return workspace-relative paths that are modified, staged, or untracked."""
    out = _git_output(ws_root, ["status", "--porcelain", "-z"])
    if not out:
        return set()
    dirty: set[str] = set()
    items = out.split(b"\0")
    i = 0
    while i < len(items):
        entry = items[i]
        if len(entry) >= 4:
            status = entry[:2].decode("ascii", errors="ignore")
            rel = entry[3:].decode("utf-8", errors="surrogateescape")
            dirty.add(rel)
            if status[0] in ("R", "C") or status[1] in ("R", "C"):
                i += 1
                if i < len(items) and items[i]:
                    dirty.add(items[i].decode("utf-8", errors="surrogateescape"))
        i += 1
    return dirty


def build_seed_metadata(ws_root: Path) -> dict[str, object]:
    """Capture git blob OIDs and mtimes for all clean tracked files in ws_root."""
    head_out = _git_output(ws_root, ["rev-parse", "HEAD"])
    commit = head_out.decode("ascii", errors="ignore").strip() if head_out else "unknown"
    blobs = collect_git_head_blobs(ws_root)
    dirty = collect_git_dirty_paths(ws_root)

    file_blobs: dict[str, list[object]] = {}
    for rel, oid in blobs.items():
        if rel in dirty:
            continue
        p = ws_root / rel
        try:
            st = p.stat()
        except OSError:
            continue
        file_blobs[rel] = [oid, st.st_mtime_ns]

    lock_hash = ""
    lock_file = ws_root / "Cargo.lock"
    if lock_file.is_file():
        try:
            lock_hash = hashlib.sha256(lock_file.read_bytes()).hexdigest()
        except OSError:
            pass

    return {
        "version": 1,
        "source_worktree": str(ws_root.resolve()),
        "commit": commit,
        "cargo_lock_sha256": lock_hash,
        "updated_at": time.time(),
        "file_blobs": file_blobs,
    }


def sync_unchanged_mtimes(ws_root: Path, meta_path: Path) -> int:
    """Align mtimes of clean tracked files whose git blob OID matches the seed."""
    if not meta_path.is_file():
        return 0
    try:
        meta = json.loads(meta_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return 0

    seed_blobs = meta.get("file_blobs")
    if not isinstance(seed_blobs, dict) or not seed_blobs:
        return 0

    wt_blobs = collect_git_head_blobs(ws_root)
    if not wt_blobs:
        return 0
    dirty = collect_git_dirty_paths(ws_root)

    synced = 0
    for rel, wt_oid in wt_blobs.items():
        if rel in dirty:
            continue
        entry = seed_blobs.get(rel)
        if not entry or len(entry) != 2:
            continue
        seed_oid, seed_mtime_ns = entry[0], int(entry[1])
        if wt_oid != seed_oid:
            continue
        target_file = ws_root / rel
        try:
            st = target_file.stat()
        except OSError:
            continue
        # Only pull newer checkout mtimes back to the exact seed mtime.
        if st.st_mtime_ns > seed_mtime_ns:
            try:
                os.utime(target_file, ns=(seed_mtime_ns, seed_mtime_ns))
                synced += 1
            except OSError:
                continue

    if synced > 0:
        # Refresh git's stat cache so subsequent `git status` stays fast.
        subprocess.run(
            ["git", "-C", str(ws_root), "update-index", "-q", "--refresh"],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            check=False,
        )
    return synced


def _reflink_copy_dir(src: Path, dst: Path) -> bool:
    """Copy a directory using CoW reflinks only (never fall back to slow full copy)."""
    try:
        res = subprocess.run(
            ["cp", "-a", "--reflink=always", str(src), str(dst)],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            check=False,
        )
        return res.returncode == 0
    except OSError:
        return False


def _remove_cargo_locks(target_dir: Path) -> None:
    for rel in (".cargo-lock", "debug/.cargo-lock", "release/.cargo-lock"):
        p = target_dir / rel
        try:
            if p.exists():
                p.unlink()
        except OSError:
            pass


def seed_worktree_target(
    ws_root: Path,
    wt_target: Path,
    git_common_dir: Path | None,
    base_dir: Path | None = None,
    quiet: bool = False,
) -> tuple[bool, int]:
    """Atomically CoW-seed wt_target from the repo golden seed if wt_target is absent."""
    if wt_target.exists() or git_common_dir is None:
        return False, 0
    if os.environ.get("CARGO_DISABLE_SEED") == "1":
        return False, 0

    seed_dir, meta_path, lock_path = seed_paths(git_common_dir, base_dir=base_dir)
    if not (seed_dir / "debug").is_dir():
        return False, 0

    lock_path.parent.mkdir(parents=True, exist_ok=True)
    wt_target.parent.mkdir(parents=True, exist_ok=True)

    t0 = time.monotonic()
    with open(lock_path, "a+") as lf:
        fcntl.flock(lf.fileno(), fcntl.LOCK_SH)
        try:
            if wt_target.exists() or not (seed_dir / "debug").is_dir():
                return False, 0
            tmp = wt_target.parent / f".{wt_target.name}.seedtmp.{os.getpid()}"
            shutil.rmtree(tmp, ignore_errors=True)
            if not _reflink_copy_dir(seed_dir, tmp):
                shutil.rmtree(tmp, ignore_errors=True)
                return False, 0
            _remove_cargo_locks(tmp)
            marker = {
                "seeded_from": str(seed_dir),
                "seeded_at": time.time(),
                "worktree": str(ws_root.resolve()),
            }
            try:
                (tmp / ".seeded_from.json").write_text(
                    json.dumps(marker, indent=2), encoding="utf-8"
                )
            except OSError:
                pass
            try:
                os.rename(tmp, wt_target)
            except OSError:
                # Another concurrent invocation in the same worktree won the race.
                shutil.rmtree(tmp, ignore_errors=True)
                return False, 0
        finally:
            fcntl.flock(lf.fileno(), fcntl.LOCK_UN)

    synced = 0
    if os.environ.get("CARGO_DISABLE_MTIME_SYNC") != "1":
        synced = sync_unchanged_mtimes(ws_root, meta_path)

    dt = time.monotonic() - t0
    if not quiet and os.environ.get("CARGO_WRAPPER_QUIET") != "1":
        print(
            f"[cargo-seed] CoW-seeded {wt_target.name} in {dt:.2f}s (synced {synced} unchanged file mtimes)",
            file=sys.stderr,
            flush=True,
        )
    return True, synced


def refresh_seed(
    ws_root: Path,
    wt_target: Path,
    git_common_dir: Path,
    base_dir: Path | None = None,
    nonblocking: bool = False,
) -> bool:
    """Atomically snapshot wt_target into the repo's golden seed via XFS reflink."""
    if not (wt_target / "debug" / "deps").is_dir():
        return False

    seed_dir, meta_path, lock_path = seed_paths(git_common_dir, base_dir=base_dir)
    lock_path.parent.mkdir(parents=True, exist_ok=True)

    flags = fcntl.LOCK_EX | (fcntl.LOCK_NB if nonblocking else 0)
    with open(lock_path, "a+") as lf:
        try:
            fcntl.flock(lf.fileno(), flags)
        except BlockingIOError:
            return False
        try:
            tmp = seed_dir.parent / f".{seed_dir.name}.tmp.{os.getpid()}"
            old = seed_dir.parent / f".{seed_dir.name}.old.{os.getpid()}"
            shutil.rmtree(tmp, ignore_errors=True)
            shutil.rmtree(old, ignore_errors=True)

            if not _reflink_copy_dir(wt_target, tmp):
                shutil.rmtree(tmp, ignore_errors=True)
                return False
            _remove_cargo_locks(tmp)
            marker = tmp / ".seeded_from.json"
            if marker.exists():
                marker.unlink()

            meta = build_seed_metadata(ws_root)
            meta_tmp = meta_path.parent / f".{meta_path.name}.tmp.{os.getpid()}"
            meta_tmp.write_text(json.dumps(meta), encoding="utf-8")

            if seed_dir.exists():
                os.rename(seed_dir, old)
            os.rename(tmp, seed_dir)
            os.replace(meta_tmp, meta_path)
            shutil.rmtree(old, ignore_errors=True)
            return True
        finally:
            fcntl.flock(lf.fileno(), fcntl.LOCK_UN)


def read_mem_available_mb(meminfo_path: Path = Path("/proc/meminfo")) -> int | None:
    try:
        for line in meminfo_path.read_text(encoding="utf-8").splitlines():
            if line.startswith("MemAvailable:"):
                parts = line.split()
                if len(parts) >= 2:
                    return int(parts[1]) // 1024
    except (OSError, ValueError):
        pass
    return None


def acquire_queue_slot(
    queue_dir: Path,
    max_slots: int,
    slot2_min_avail_mb: int,
    cwd: Path,
    quiet: bool = False,
    mem_reader=read_mem_available_mb,
) -> tuple[int, int]:
    """Acquire a memory-aware global build slot via flock. Returns (fd, slot_idx)."""
    queue_dir.mkdir(parents=True, exist_ok=True)
    max_slots = max(1, max_slots)
    notified = False
    t_wait0 = time.monotonic()

    while True:
        avail_mb = mem_reader()
        if max_slots >= 2 and avail_mb is not None and avail_mb < slot2_min_avail_mb:
            allowed = 1
        else:
            allowed = max_slots

        for idx in range(allowed):
            lock_file = queue_dir / f"slot-{idx}.lock"
            fd = os.open(lock_file, os.O_CREAT | os.O_RDWR, 0o600)
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                os.close(fd)
                continue
            try:
                os.ftruncate(fd, 0)
                os.lseek(fd, 0, os.SEEK_SET)
                info = json.dumps(
                    {
                        "pid": os.getpid(),
                        "slot": idx,
                        "started_at": time.time(),
                        "cwd": str(cwd),
                    }
                )
                os.write(fd, (info + "\n").encode("utf-8"))
            except OSError:
                pass
            if notified and not quiet and os.environ.get("CARGO_WRAPPER_QUIET") != "1":
                waited = time.monotonic() - t_wait0
                print(
                    f"[cargo-queue] acquired slot {idx} after {waited:.1f}s",
                    file=sys.stderr,
                    flush=True,
                )
            return fd, idx

        if not notified and not quiet and os.environ.get("CARGO_WRAPPER_QUIET") != "1":
            mem_note = (
                f", MemAvailable={avail_mb}MB (<{slot2_min_avail_mb}MB -> 1 slot)"
                if (max_slots >= 2 and avail_mb is not None and avail_mb < slot2_min_avail_mb)
                else ""
            )
            print(
                f"[cargo-queue] waiting for build slot (allowed={allowed}/{max_slots}{mem_note})...",
                file=sys.stderr,
                flush=True,
            )
            notified = True
        time.sleep(0.25)


def run_cargo_wrapped(argv: list[str]) -> int:
    real_cargo = find_real_cargo()
    if os.environ.get("CARGO_WRAPPER_BYPASS") == "1":
        os.execv(real_cargo, [real_cargo, *argv])

    parsed = parse_cargo_invocation(argv)
    subcmd = parsed["subcmd"]
    is_quiet = bool(parsed["is_quiet"])

    if (
        subcmd is None
        or parsed["has_help_or_version"]
        or subcmd in PASSTHROUGH_SUBCOMMANDS
    ):
        os.execv(real_cargo, [real_cargo, *argv])

    start_dir = Path.cwd()
    if parsed["chdir_hint"]:
        start_dir = (start_dir / str(parsed["chdir_hint"])).resolve()
    elif parsed["manifest_hint"]:
        start_dir = (start_dir / str(parsed["manifest_hint"])).resolve().parent

    ws_root = find_workspace_root(start_dir)
    if ws_root is None:
        os.execv(real_cargo, [real_cargo, *argv])

    env = os.environ.copy()
    base_dir = _env_path("CARGO_WT_BASE_DIR", DEFAULT_WT_BASE_DIR)
    managed = should_manage_target_dir(env, bool(parsed["has_explicit_target_dir"]))
    git_common = find_git_common_dir(ws_root)
    wt_target: Path | None = None

    if managed:
        wt_target = worktree_target_dir(ws_root, base_dir=base_dir)
        env["CARGO_TARGET_DIR"] = str(wt_target)

    if subcmd == "clean":
        os.execve(real_cargo, [real_cargo, *argv], env)

    if managed and wt_target is not None:
        seed_worktree_target(
            ws_root, wt_target, git_common, base_dir=base_dir, quiet=is_quiet
        )

    use_queue = (
        os.environ.get("CARGO_QUEUE_BYPASS") != "1"
        and os.environ.get("CARGO_QUEUE_HELD") != "1"
    )
    slot_fd: int | None = None
    if use_queue:
        queue_dir = _env_path("CARGO_QUEUE_DIR", DEFAULT_QUEUE_DIR)
        max_slots = int(os.environ.get("CARGO_MAX_CONCURRENT", str(DEFAULT_MAX_CONCURRENT)))
        min_avail = int(
            os.environ.get("CARGO_SLOT2_MIN_AVAIL_MB", str(DEFAULT_SLOT2_MIN_AVAIL_MB))
        )
        slot_fd, _slot_idx = acquire_queue_slot(
            queue_dir=queue_dir,
            max_slots=max_slots,
            slot2_min_avail_mb=min_avail,
            cwd=ws_root,
            quiet=is_quiet,
        )
        env["CARGO_QUEUE_HELD"] = "1"

    try:
        proc = subprocess.run([real_cargo, *argv], env=env)
        rc = proc.returncode
    finally:
        if slot_fd is not None:
            try:
                fcntl.flock(slot_fd, fcntl.LOCK_UN)
            finally:
                os.close(slot_fd)

    # Self-healing: if no seed exists yet (e.g. after reboot), promote this warm target.
    if (
        rc == 0
        and managed
        and wt_target is not None
        and git_common is not None
        and subcmd in SEED_PROMOTE_SUBCOMMANDS
        and os.environ.get("CARGO_DISABLE_AUTO_SEED") != "1"
    ):
        seed_dir, _meta_path, _lock_path = seed_paths(git_common, base_dir=base_dir)
        if not (seed_dir / "debug").is_dir() and (wt_target / "debug" / "deps").is_dir():
            if refresh_seed(
                ws_root, wt_target, git_common, base_dir=base_dir, nonblocking=True
            ):
                if not is_quiet and os.environ.get("CARGO_WRAPPER_QUIET") != "1":
                    print(
                        f"[cargo-seed] initialized golden seed from {ws_root.name}",
                        file=sys.stderr,
                        flush=True,
                    )

    return rc


def _active_worktree_paths(git_common_dir: Path) -> set[Path]:
    """Return resolved paths of all currently registered git worktrees."""
    out = _git_output(git_common_dir, ["worktree", "list", "--porcelain"])
    if not out:
        return set()
    active: set[Path] = set()
    for line in out.decode("utf-8", errors="replace").splitlines():
        if line.startswith("worktree "):
            p = Path(line[len("worktree ") :].strip())
            if p.exists():
                active.add(p.resolve())
    return active


def _is_target_locked(target_dir: Path) -> bool:
    for rel in (".cargo-lock", "debug/.cargo-lock"):
        p = target_dir / rel
        if not p.exists():
            continue
        try:
            fd = os.open(p, os.O_RDWR)
        except OSError:
            continue
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            fcntl.flock(fd, fcntl.LOCK_UN)
        except BlockingIOError:
            return True
        finally:
            os.close(fd)
    return False


def _dir_apparent_mb(path: Path) -> float:
    total = 0
    if not path.exists():
        return 0.0
    for root, _dirs, files in os.walk(path):
        for f in files:
            try:
                total += os.lstat(os.path.join(root, f)).st_size
            except OSError:
                pass
    return total / (1024 * 1024)


def run_seed_cli(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(
        prog="cargo-seed",
        description="Manage XFS CoW Cargo golden seeds and per-worktree target dirs.",
    )
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_status = sub.add_parser("status", help="Show seed, queue slots, and worktree target dirs")
    p_status.add_argument("path", nargs="?", default=".")

    p_refresh = sub.add_parser("refresh", help="Refresh golden seed from this worktree's target dir")
    p_refresh.add_argument("path", nargs="?", default=".")

    p_sync = sub.add_parser("sync-mtimes", help="Align unchanged tracked file mtimes to current seed")
    p_sync.add_argument("path", nargs="?", default=".")

    p_prune = sub.add_parser("prune", help="Prune stale per-worktree target directories")
    p_prune.add_argument("--max-age-days", type=float, default=7.0)
    p_prune.add_argument("--clean-legacy", action="store_true", help="Also remove legacy /tmp/cargo_build if unlocked")
    p_prune.add_argument("--dry-run", action="store_true")
    p_prune.add_argument("path", nargs="?", default=".")

    args = parser.parse_args(argv)
    base_dir = _env_path("CARGO_WT_BASE_DIR", DEFAULT_WT_BASE_DIR)
    queue_dir = _env_path("CARGO_QUEUE_DIR", DEFAULT_QUEUE_DIR)

    ws_root = find_workspace_root(Path(args.path).resolve())
    git_common = find_git_common_dir(ws_root) if ws_root else None

    if args.cmd == "refresh":
        if ws_root is None or git_common is None:
            print("Error: not inside a git-backed Cargo workspace", file=sys.stderr)
            return 1
        wt_target = worktree_target_dir(ws_root, base_dir=base_dir)
        if not (wt_target / "debug" / "deps").is_dir():
            print(
                f"Error: worktree target dir {wt_target} has no compiled debug/deps yet. Build first.",
                file=sys.stderr,
            )
            return 1
        t0 = time.monotonic()
        ok = refresh_seed(ws_root, wt_target, git_common, base_dir=base_dir)
        if not ok:
            print("Error: failed to refresh seed (is XFS/CoW reflink supported?)", file=sys.stderr)
            return 1
        seed_dir, meta_path, _ = seed_paths(git_common, base_dir=base_dir)
        meta = json.loads(meta_path.read_text(encoding="utf-8"))
        print(
            f"Refreshed golden seed {seed_dir} from {ws_root} "
            f"(commit={meta['commit'][:10]}, files={len(meta['file_blobs'])}) in {time.monotonic()-t0:.2f}s"
        )
        return 0

    if args.cmd == "sync-mtimes":
        if ws_root is None or git_common is None:
            print("Error: not inside a git-backed Cargo workspace", file=sys.stderr)
            return 1
        _seed_dir, meta_path, _ = seed_paths(git_common, base_dir=base_dir)
        if not meta_path.is_file():
            print("Error: no golden seed metadata found yet", file=sys.stderr)
            return 1
        t0 = time.monotonic()
        synced = sync_unchanged_mtimes(ws_root, meta_path)
        print(f"Synced {synced} unchanged file mtimes in {ws_root} ({time.monotonic()-t0:.2f}s)")
        return 0

    if args.cmd == "status":
        avail = read_mem_available_mb()
        print(f"MemAvailable: {avail} MiB | Queue dir: {queue_dir} | Base dir: {base_dir}")
        if queue_dir.is_dir():
            for lf in sorted(queue_dir.glob("slot-*.lock")):
                fd = os.open(lf, os.O_RDWR)
                try:
                    fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    fcntl.flock(fd, fcntl.LOCK_UN)
                    state = "idle"
                except BlockingIOError:
                    state = f"BUSY ({lf.read_text(encoding='utf-8', errors='ignore').strip()})"
                finally:
                    os.close(fd)
                print(f"  {lf.name}: {state}")
        if git_common is not None:
            seed_dir, meta_path, _ = seed_paths(git_common, base_dir=base_dir)
            if meta_path.is_file():
                meta = json.loads(meta_path.read_text(encoding="utf-8"))
                age_h = (time.time() - float(meta.get("updated_at", 0))) / 3600.0
                print(
                    f"Seed ({seed_dir}): commit={str(meta.get('commit',''))[:10]} "
                    f"source={meta.get('source_worktree')} files={len(meta.get('file_blobs', {}))} "
                    f"age={age_h:.1f}h"
                )
            else:
                print(f"Seed ({seed_dir}): not initialized")
        if base_dir.is_dir():
            print("Worktree target dirs:")
            for entry in sorted(base_dir.iterdir()):
                if entry.name.startswith("_") or entry.name.startswith(".") or not entry.is_dir():
                    continue
                age_h = (time.time() - entry.stat().st_mtime) / 3600.0
                print(f"  {entry.name:40s} age={age_h:5.1f}h")
        legacy = _env_path("CARGO_LEGACY_TARGET_DIR", DEFAULT_LEGACY_TARGET_DIR)
        if legacy.exists():
            print(f"Legacy shared dir still present: {legacy} (run `cargo-seed prune --clean-legacy` to remove)")
        return 0

    if args.cmd == "prune":
        now = time.time()
        cutoff = now - args.max_age_days * 86400.0
        active_wt_targets: set[str] = set()
        if git_common is not None:
            for wt in _active_worktree_paths(git_common):
                active_wt_targets.add(worktree_target_dir(wt, base_dir=base_dir).name)

        removed = 0
        if base_dir.is_dir():
            for entry in sorted(base_dir.iterdir()):
                if entry.name.startswith("_") or not entry.is_dir():
                    continue
                if entry.name.startswith("."):
                    # Stale temp dir from crashed seed clone
                    if now - entry.stat().st_mtime > 3600:
                        print(f"{'[dry-run] ' if args.dry_run else ''}remove temp {entry}")
                        if not args.dry_run:
                            shutil.rmtree(entry, ignore_errors=True)
                        removed += 1
                    continue
                is_orphaned = bool(active_wt_targets) and entry.name not in active_wt_targets
                is_old = entry.stat().st_mtime < cutoff
                if (is_orphaned or is_old) and not _is_target_locked(entry):
                    reason = "orphaned" if is_orphaned else f">{args.max_age_days}d old"
                    print(f"{'[dry-run] ' if args.dry_run else ''}remove {entry} ({reason})")
                    if not args.dry_run:
                        shutil.rmtree(entry, ignore_errors=True)
                    removed += 1

        if args.clean_legacy:
            legacy = _env_path("CARGO_LEGACY_TARGET_DIR", DEFAULT_LEGACY_TARGET_DIR)
            if legacy.is_dir():
                if _is_target_locked(legacy):
                    print(f"Skipping {legacy}: currently locked by an active cargo process")
                else:
                    print(f"{'[dry-run] ' if args.dry_run else ''}remove legacy {legacy}")
                    if not args.dry_run:
                        shutil.rmtree(legacy, ignore_errors=True)
                    removed += 1
        print(f"Prune complete ({removed} directories {'would be ' if args.dry_run else ''}removed).")
        return 0

    return 1


def main(argv: list[str] | None = None) -> int:
    args = list(sys.argv[1:] if argv is None else argv)
    prog = Path(sys.argv[0]).name
    if prog == "cargo-seed" or (args and args[0] == "--seed-cli"):
        if args and args[0] == "--seed-cli":
            args = args[1:]
        return run_seed_cli(args)
    return run_cargo_wrapped(args)


if __name__ == "__main__":
    raise SystemExit(main())
