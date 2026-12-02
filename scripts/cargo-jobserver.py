#!/usr/bin/env python3
"""Ensure a shared GNU Make FIFO jobserver is running for Cargo/rustc."""

from __future__ import annotations

import argparse
import fcntl
import os
from pathlib import Path
import signal
import stat
import subprocess
import sys
import time

DEFAULT_FIFO = "/tmp/cargo-jobserver.fifo"
DEFAULT_TOKENS = 4


def _lock_path(fifo: Path) -> Path:
    return Path(f"{fifo}.lock")


def _try_acquire_lock(lock_file: Path) -> int | None:
    lock_file.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(lock_file, os.O_CREAT | os.O_RDWR, 0o600)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        os.close(fd)
        return None
    return fd


def _read_pid(lock_file: Path) -> int | None:
    try:
        return int(lock_file.read_text(encoding="utf-8").strip())
    except (OSError, ValueError):
        return None


def _is_jobserver_pid(pid: int) -> bool:
    try:
        cmdline = Path(f"/proc/{pid}/cmdline").read_bytes()
    except OSError:
        return False
    return b"cargo-jobserver.py" in cmdline and b"--serve" in cmdline


def _is_fifo(path: Path) -> bool:
    try:
        return stat.S_ISFIFO(path.stat().st_mode)
    except OSError:
        return False


def _stop_existing(lock_file: Path, timeout: float = 2.0) -> None:
    pid = _read_pid(lock_file)
    if pid is None or pid == os.getpid() or not _is_jobserver_pid(pid):
        return
    try:
        os.kill(pid, signal.SIGTERM)
    except ProcessLookupError:
        return
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        fd = _try_acquire_lock(lock_file)
        if fd is not None:
            os.close(fd)
            return
        time.sleep(0.02)
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        return
    deadline = time.monotonic() + 1.0
    while time.monotonic() < deadline:
        fd = _try_acquire_lock(lock_file)
        if fd is not None:
            os.close(fd)
            return
        time.sleep(0.02)


def _serve(fifo: Path, tokens: int, ready_fd: int | None) -> int:
    lock_file = _lock_path(fifo)
    lock_fd = _try_acquire_lock(lock_file)
    if lock_fd is None:
        deadline = time.monotonic() + 2.0
        while not _is_fifo(fifo) and time.monotonic() < deadline:
            time.sleep(0.01)
        if ready_fd is not None:
            msg = b"ALREADY\n" if _is_fifo(fifo) else b"ERR:lock held without FIFO\n"
            os.write(ready_fd, msg)
            os.close(ready_fd)
        return 0 if _is_fifo(fifo) else 1

    tmp_fifo = fifo.parent / f".{fifo.name}.tmp.{os.getpid()}"
    fifo_fd = -1
    try:
        os.ftruncate(lock_fd, 0)
        os.lseek(lock_fd, 0, os.SEEK_SET)
        os.write(lock_fd, f"{os.getpid()}\n".encode("ascii"))

        fifo.parent.mkdir(parents=True, exist_ok=True)
        try:
            tmp_fifo.unlink()
        except FileNotFoundError:
            pass
        os.mkfifo(tmp_fifo, 0o600)
        fifo_fd = os.open(tmp_fifo, os.O_RDWR | os.O_NONBLOCK)
        written = os.write(fifo_fd, b"+" * tokens)
        if written != tokens:
            raise RuntimeError(f"Short write seeding FIFO: {written}/{tokens}")
        os.replace(tmp_fifo, fifo)
    except Exception as exc:
        if fifo_fd >= 0:
            os.close(fifo_fd)
        try:
            tmp_fifo.unlink()
        except OSError:
            pass
        os.close(lock_fd)
        if ready_fd is not None:
            os.write(ready_fd, f"ERR:{exc}\n".encode("utf-8", errors="replace"))
            os.close(ready_fd)
        raise

    stop = False

    def _handle_stop(_signum: int, _frame: object) -> None:
        nonlocal stop
        stop = True

    signal.signal(signal.SIGTERM, _handle_stop)
    signal.signal(signal.SIGINT, _handle_stop)

    if ready_fd is not None:
        os.write(ready_fd, b"OK\n")
        os.close(ready_fd)

    try:
        while not stop:
            signal.pause()
    finally:
        os.close(fifo_fd)
        os.close(lock_fd)
    return 0


def ensure_running(fifo: Path, tokens: int, reset: bool = False) -> None:
    lock_file = _lock_path(fifo)
    if reset:
        _stop_existing(lock_file)
    else:
        lock_fd = _try_acquire_lock(lock_file)
        if lock_fd is None:
            if _is_fifo(fifo):
                return
            _stop_existing(lock_file)
        else:
            os.close(lock_fd)

    ready_r, ready_w = os.pipe()
    try:
        cmd = [
            sys.executable,
            str(Path(__file__).resolve()),
            "--serve",
            "--fifo",
            str(fifo),
            "--tokens",
            str(tokens),
            "--ready-fd",
            str(ready_w),
        ]
        subprocess.Popen(
            cmd,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
            pass_fds=(ready_w,),
        )
    finally:
        os.close(ready_w)

    chunks: list[bytes] = []
    try:
        while True:
            data = os.read(ready_r, 4096)
            if not data:
                break
            chunks.append(data)
    finally:
        os.close(ready_r)

    status = b"".join(chunks).decode("utf-8", errors="replace").strip()
    if status not in ("OK", "ALREADY"):
        raise RuntimeError(f"Failed to start cargo jobserver: {status or 'no status'}")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fifo", default=DEFAULT_FIFO, help="Jobserver FIFO path")
    parser.add_argument(
        "--tokens", type=int, default=DEFAULT_TOKENS, help="Extra FIFO tokens"
    )
    parser.add_argument(
        "--reset", action="store_true", help="Recreate and re-seed the FIFO"
    )
    parser.add_argument("--serve", action="store_true", help=argparse.SUPPRESS)
    parser.add_argument("--ready-fd", type=int, default=None, help=argparse.SUPPRESS)
    args = parser.parse_args(argv)

    if args.tokens < 1:
        parser.error("--tokens must be at least 1")

    fifo = Path(args.fifo)
    if args.serve:
        return _serve(fifo, args.tokens, args.ready_fd)

    ensure_running(fifo, args.tokens, reset=args.reset)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
