#!/usr/bin/env python3
"""Send "hi" to Codex, Antigravity Hydrogen, and Antigravity Opus 5.5 every 15 minutes.

Run with: python3 codex_ping.py
Run a single pass with: python3 codex_ping.py --once
Stop with Ctrl-C.
"""

import argparse
import fcntl
import json
import os
import subprocess
import tempfile
import time
from typing import TextIO


INTERVAL_SECONDS = 15 * 60
PING_TIMEOUT_SECONDS = 120
AGY_MODELS = (
    "gemini-4-hydrogen-low",
    "claude-opus-5-5-low",
)


def _isolated_env() -> dict[str, str]:
    env = os.environ.copy()
    env.pop("CODEX_ATTN_EMACS_INSTANCE_ID", None)
    env.pop("CODEX_ATTN_TERMINAL_ID", None)
    return env


def _acquire_lock() -> TextIO | None:
    lock_path = os.path.join(
        tempfile.gettempdir(), f"codex_ping-{os.getuid()}.lock"
    )
    lock_file = open(lock_path, "w", encoding="utf-8")
    try:
        fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        lock_file.close()
        return None
    lock_file.write(f"{os.getpid()}\n")
    lock_file.flush()
    return lock_file


def _run_quiet(cmd: list[str], env: dict[str, str], cwd: str) -> None:
    try:
        subprocess.run(
            cmd,
            cwd=cwd,
            env=env,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=PING_TIMEOUT_SECONDS,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        pass


def send_codex_hi(env: dict[str, str], cwd: str) -> None:
    _run_quiet(
        [
            "codex",
            "exec",
            "--ephemeral",
            "--model",
            "gpt-5.6-luna",
            "--config",
            'model_reasoning_effort="none"',
            "hi",
        ],
        env,
        cwd,
    )


def send_agy_hi(model: str, env: dict[str, str], cwd: str) -> None:
    try:
        result = subprocess.run(
            [
                "agy",
                "--output-format",
                "json",
                "--disable-slash-commands",
                "--model",
                model,
                "-p",
                "hi",
            ],
            cwd=cwd,
            env=env,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=PING_TIMEOUT_SECONDS,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return

    conversation_id = None
    try:
        payload = json.loads((result.stdout or "").strip() or "{}")
        if isinstance(payload, dict):
            conversation_id = payload.get("conversation_id")
    except json.JSONDecodeError:
        pass

    if isinstance(conversation_id, str) and conversation_id:
        _run_quiet(
            ["agy", "conversations", "clean", "--yes", conversation_id],
            env,
            cwd,
        )


def send_hi() -> None:
    env = _isolated_env()
    cwd = tempfile.gettempdir()
    send_codex_hi(env, cwd)
    for model in AGY_MODELS:
        send_agy_hi(model, env, cwd)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--once",
        action="store_true",
        help="Send one round of pings and exit.",
    )
    args = parser.parse_args()

    if args.once:
        send_hi()
        return

    lock_file = _acquire_lock()
    if lock_file is None:
        return

    try:
        while True:
            send_hi()
            time.sleep(INTERVAL_SECONDS)
    finally:
        lock_file.close()


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        pass
