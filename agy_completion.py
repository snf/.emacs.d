"""Read AGY's saved state to recognize a stopped turn with dormant timers."""

import hashlib
import json
import sqlite3
from collections import defaultdict
from contextlib import closing
from pathlib import Path


IDLE = "CASCADE_RUN_STATUS_IDLE"
# CortexStepStatus values from the AGY 1.5 and 1.6 stores. Unknown statuses
# need verification, just like pending, generating, queued, and waiting steps.
TERMINAL_STEP_STATUSES = (3, 4, 5, 6, 7, 12)


def data_dir(transcript, thread_id):
    """Find the local AGY store associated with this hook's transcript."""
    if not isinstance(transcript, str):
        return None
    path = Path(transcript).expanduser()
    if (path.parts[-5:-1] != ("brain", thread_id, ".system_generated", "logs")
            or path.name not in ("transcript.jsonl", "transcript_full.jsonl")):
        return None
    return path.parents[4]


def reply_id(entry):
    content = entry.get("content")
    index, created = entry.get("step_index"), entry.get("created_at")
    if not (entry.get("type") == "PLANNER_RESPONSE" and entry.get("status") == "DONE"
            and not entry.get("tool_calls") and isinstance(content, str) and content.strip()
            and type(index) is int and index >= 0 and isinstance(created, str) and created):
        return None
    # Compact and full transcripts can contain different text for this step.
    digest = hashlib.sha256(created.encode()).hexdigest()
    return f"agy-reply:{index}:{digest}"


def tail_reply(transcript):
    """Identify the final transcript step, with a bounded read at hook time."""
    if not isinstance(transcript, str):
        return None
    try:
        with Path(transcript).expanduser().open("rb") as stream:
            stream.seek(0, 2)
            offset = max(0, stream.tell() - 256 * 1024)
            stream.seek(offset)
            if offset:
                stream.readline(256 * 1024)
            lines = stream.read(256 * 1024).rstrip().rsplit(b"\n", 1)
        entry = json.loads(lines[-1])
        if isinstance(entry, dict) and (identity := reply_id(entry)):
            return entry["step_index"], identity
    except (OSError, ValueError, RecursionError):
        pass
    return None


def _varint(data, offset):
    result = 0
    for shift in range(0, 64, 7):
        byte = data[offset]
        offset += 1
        result |= (byte & 127) << shift
        if byte < 128:
            return result, offset
    raise ValueError("invalid protobuf varint")


def _messages(data, number):
    """Yield a protobuf field's length-delimited values without decoding prompts."""
    offset = 0
    while offset < len(data):
        tag, offset = _varint(data, offset)
        field, wire = divmod(tag, 8)
        if wire == 0:
            _, offset = _varint(data, offset)
            continue
        if wire == 2:
            size, offset = _varint(data, offset)
        elif wire in (1, 5):
            size = 8 if wire == 1 else 4
        else:
            raise ValueError("unsupported protobuf wire type")
        end = offset + size
        if not field or end > len(data):
            raise ValueError("invalid protobuf field")
        if field == number and wire == 2:
            yield data[offset:end]
        offset = end


def _schedule_registration(status, step_format, payload):
    if status != 2 or step_format != 0 or not payload:
        return False
    try:
        # Serialized CortexStep.generic -> result -> display data. AGY stores
        # this type separately from the free-form task description and prompt.
        generic, = _messages(payload, 140)
        result, = _messages(generic, 2)
        display, = _messages(result, 3)
        kind, = _messages(display, 6)
        if kind not in (b"timer", b"schedule"):
            return False
        args = {}
        for pair in _messages(generic, 1):
            key, = _messages(pair, 1)
            value, = _messages(pair, 2)
            args[key] = value
        if kind == b"schedule":
            return bool(args.get(b"CronExpression")) and args.get(b"IsDaemon") == b"true"
        return (int(args.get(b"DurationSeconds", b"0")) > 0
                and args.get(b"TimerCondition", b"never") == b"never")
    except (ValueError, IndexError, TypeError):
        return False


def _read_database(path):
    return closing(sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True, timeout=0.15))


def _family_idle(rows, children, root):
    seen = {root}
    pending = list(children[root])
    while pending:
        child = pending.pop()
        if child in seen:
            continue
        seen.add(child)
        row = rows.get(child)
        if row is None or row[:3] != (IDLE, 0, 0):
            return False
        pending.extend(children[child])
    return True


def ready(directory, thread_id, reply_index):
    """Verify that this exact reply is current and only schedules can remain."""
    try:
        rows, children = {}, defaultdict(set)
        with _read_database(directory / "conversation_summaries.db") as db:
            for ident, status, busy, waiting, count, parent, spawner in db.execute(
                "SELECT conversation_id, status, not_fully_idle, has_waiting_steps, step_count, "
                "parent_conversation_id, spawner_conversation_id FROM conversation_summaries"
            ):
                rows[ident] = (status, busy, waiting, count, parent, spawner)
                for owner in {parent, spawner} - {None, ""}:
                    children[owner].add(ident)

        root = rows.get(thread_id)
        if root is None or root[0] != IDLE or root[2:] != (0, reply_index + 1, "", ""):
            return False
        if root[1] not in (0, 1) or not _family_idle(rows, children, thread_id):
            return False

        with _read_database(directory / "conversations" / (thread_id + ".db")) as db:
            db.execute("BEGIN")
            latest = db.execute("SELECT idx, step_type, status FROM steps ORDER BY idx DESC LIMIT 1").fetchone()
            if latest != (reply_index, 15, 3):  # PLANNER_RESPONSE, DONE
                return False
            placeholders = ", ".join("?" for _ in TERMINAL_STEP_STATUSES)
            active = db.execute(
                f"SELECT status, step_format, step_payload FROM steps WHERE status NOT IN ({placeholders})",
                TERMINAL_STEP_STATUSES,
            ).fetchall()
        if not active:
            return root[1] == 0
        return all(_schedule_registration(*step) for step in active)
    except (OSError, sqlite3.Error, ValueError):
        return False
