"""Tests for scripts/cargo-jobserver.py."""

from __future__ import annotations

import os
from pathlib import Path
import signal
import stat
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parent.parent / "scripts" / "cargo-jobserver.py"


def _read_pid(fifo: Path) -> int:
    return int(Path(f"{fifo}.lock").read_text(encoding="utf-8").strip())


def _stop_pid(pid: int) -> None:
    try:
        os.kill(pid, signal.SIGTERM)
    except ProcessLookupError:
        pass


class CargoJobserverTests(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory(prefix="cargo-jobserver-test-")
        self.fifo = Path(self._tmp.name) / "jobserver.fifo"
        self._pids: list[int] = []

    def tearDown(self) -> None:
        if Path(f"{self.fifo}.lock").exists():
            try:
                self._pids.append(_read_pid(self.fifo))
            except (OSError, ValueError):
                pass
        for pid in self._pids:
            _stop_pid(pid)
        self._tmp.cleanup()

    def _run(self, *extra: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--fifo", str(self.fifo), *extra],
            check=True,
            capture_output=True,
            text=True,
            timeout=10,
        )

    def test_start_idempotent_and_seeds_tokens(self) -> None:
        self._run()
        self.assertTrue(stat.S_ISFIFO(self.fifo.stat().st_mode))
        pid1 = _read_pid(self.fifo)
        self._pids.append(pid1)

        # Calling again keeps the same anchor and does not duplicate tokens.
        self._run()
        self.assertEqual(_read_pid(self.fifo), pid1)

        fd = os.open(self.fifo, os.O_RDWR | os.O_NONBLOCK)
        try:
            tokens = os.read(fd, 64)
            self.assertEqual(tokens, b"++++")
            with self.assertRaises(BlockingIOError):
                os.read(fd, 1)
            # Return tokens so clients/cleanup stay consistent.
            os.write(fd, tokens)
        finally:
            os.close(fd)

    def test_reset_replaces_anchor_and_reseeds_after_token_leak(self) -> None:
        self._run()
        pid1 = _read_pid(self.fifo)
        self._pids.append(pid1)
        ino1 = self.fifo.stat().st_ino

        # Simulate leaked tokens by draining without returning.
        fd = os.open(self.fifo, os.O_RDWR | os.O_NONBLOCK)
        try:
            self.assertEqual(os.read(fd, 2), b"++")
        finally:
            os.close(fd)

        self._run("--reset")
        pid2 = _read_pid(self.fifo)
        self._pids.append(pid2)
        ino2 = self.fifo.stat().st_ino

        self.assertNotEqual(pid1, pid2)
        self.assertNotEqual(ino1, ino2)

        fd = os.open(self.fifo, os.O_RDWR | os.O_NONBLOCK)
        try:
            self.assertEqual(os.read(fd, 64), b"++++")
        finally:
            os.close(fd)

    def test_recovers_if_fifo_was_deleted(self) -> None:
        self._run()
        pid1 = _read_pid(self.fifo)
        self._pids.append(pid1)

        self.fifo.unlink()
        self.assertFalse(self.fifo.exists())

        self._run()
        self.assertTrue(stat.S_ISFIFO(self.fifo.stat().st_mode))
        pid2 = _read_pid(self.fifo)
        self._pids.append(pid2)
        self.assertNotEqual(pid1, pid2)


if __name__ == "__main__":
    unittest.main()
