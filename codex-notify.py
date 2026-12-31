#!/usr/bin/env python3
import fcntl
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
import time
from contextlib import contextmanager
from pathlib import Path

import agy_completion


CONTEXT_MESSAGE_MAX_CHARS = 16_384
CONTEXT_TRUNCATION_MARKER = "\n...[truncated]...\n"
AGY_RECHECK_DELAYS = (0.5, 1, 2, 4, 8, 15, 30, 60)


def _pick(event, *keys):
    for key in keys:
        value = event.get(key)
        if value is not None:
            return value
    return None


def _pick_any(event, *keys):
    value = _pick(event, *keys)
    if value is not None:
        return value
    for parent_key in ("session", "data", "payload"):
        parent = event.get(parent_key)
        if isinstance(parent, dict):
            nested = _pick(parent, *keys)
            if nested is not None:
                return nested
    return None


def _normalize_provider(provider):
    text = (provider or "codex").strip().lower()
    if not text:
        return "codex"
    return text.replace(" ", "_")


def _parse_args():
    provider_env = os.environ.get("CODEX_ATTN_PROVIDER")
    provider = provider_env or "codex"
    provider_explicit = bool(provider_env)
    state_dir = os.environ.get("CODEX_ATTN_STATE_DIR")
    payload_arg = None

    args = iter(sys.argv[1:])
    for arg in args:
        if arg in ("-p", "--provider"):
            provider = next(args, provider)
            provider_explicit = True
        elif arg.startswith("--provider="):
            provider = arg.split("=", 1)[1]
            provider_explicit = True
        elif arg == "--state-dir":
            state_dir = next(args, state_dir)
        elif arg.startswith("--state-dir="):
            state_dir = arg.split("=", 1)[1]
        elif payload_arg is None:
            payload_arg = arg

    return _normalize_provider(provider), state_dir, payload_arg, provider_explicit


def _read_payload(payload_arg):
    if payload_arg:
        return payload_arg

    # Newer hook runners may send payload on stdin instead of argv.
    stdin_text = sys.stdin.read()
    if stdin_text:
        return stdin_text.strip()

    return ""


def _is_turn_complete(event):
    event_type = _pick_any(event, "type", "event_type", "eventType")
    if not event_type:
        # Some payload variants are already scoped to turn completion.
        return _pick_any(
            event,
            "thread_id",
            "threadId",
            "thread-id",
            "session_id",
            "sessionId",
            "sessionID",
            "id",
        ) is not None

    normalized = (
        str(event_type)
        .strip()
        .lower()
        .replace("-", "_")
        .replace(".", "_")
        .replace(" ", "_")
    )

    if normalized in (
        "agent-turn-complete",
        "agent_turn_complete",
        "turn-complete",
        "turn_complete",
        "session-completed",
        "session_completed",
        "session-complete",
        "session_complete",
        "completed",
    ):
        return True

    return normalized.endswith("_completed") or normalized.endswith("_complete")


def _debug_log(provider, payload, event):
    debug_path = os.environ.get("CODEX_ATTN_DEBUG_FILE")
    if not debug_path:
        return
    try:
        with open(debug_path, "a", encoding="utf-8") as f:
            f.write(
                json.dumps(
                    {
                        "ts": time.time(),
                        "provider": provider,
                        "argv": sys.argv,
                        "payload": payload,
                        "event": event,
                    },
                    ensure_ascii=True,
                )
            )
            f.write("\n")
    except Exception:
        pass


def _read_json_file(path):
    try:
        with open(path, "r", encoding="utf-8") as f:
            data = json.load(f)
        return data if isinstance(data, dict) else None
    except (OSError, ValueError, TypeError):
        return None


def _atomic_write_json(path, data):
    directory = os.path.dirname(path)
    os.makedirs(directory, mode=0o700, exist_ok=True)
    fd, tmp_path = tempfile.mkstemp(
        prefix=f".{os.path.basename(path)}.", suffix=".tmp", dir=directory
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(data, f, ensure_ascii=True)
        os.replace(tmp_path, path)
    finally:
        try:
            os.unlink(tmp_path)
        except FileNotFoundError:
            pass


def _same_turn(old, data):
    turn_id = data.get("turn_id")
    return (
        turn_id is not None
        and isinstance(old, dict)
        and old.get("thread_id") == data.get("thread_id")
        and old.get("provider") == data.get("provider")
        and old.get("turn_id") == turn_id
    )


def _state_dir(provider, configured):
    if configured:
        return configured
    cache_home = os.environ.get("XDG_CACHE_HOME", os.path.expanduser("~/.cache"))
    return os.path.join(cache_home, provider, "threads")


def _acknowledged(path, event_id):
    if event_id is None:
        return False
    path = Path(path)
    receipt = _read_json_file(path.with_name("acknowledged") / path.name)
    return bool(receipt and event_id in receipt.get("turn_ids", []))


def _valid_thread_id(thread_id):
    return isinstance(thread_id, str) and re.fullmatch(r"[A-Za-z0-9_-]+", thread_id) is not None


def _mark_question_resolved(path, data):
    if (
        data and data.get("request_id") and not data.get("question_resolved")
        and not _acknowledged(path, data["request_id"])
    ):
        _atomic_write_json(path, {**data, "question_resolved": True})


def _notify_question(provider, state_dir, thread_id, identity, event):
    request_id = event.get("request_id")
    if not (_valid_thread_id(thread_id) and all(identity)
            and isinstance(request_id, str) and request_id):
        return

    # Scope receipts to the request and the terminal that received it.
    digest = hashlib.sha256(json.dumps([request_id, *identity]).encode()).hexdigest()
    path = Path(state_dir) / f"question-{thread_id}.{digest}.json"
    old = _read_json_file(path)
    if event["type"] == "question-resolved":
        _mark_question_resolved(path, old)
    elif not old and not _acknowledged(path, request_id):
        now = time.time()
        _atomic_write_json(path, {
            "state_version": 3,
            "type": "question-asked",
            "thread_id": thread_id,
            "provider": provider,
            "request_id": request_id,
            "cwd": event.get("cwd"),
            "pending_since": now,
            "last_event_ts": now,
            "emacs_instance_id": identity[0],
            "terminal_id": identity[1],
        })


def _context_dir(provider):
    if provider == "codex":
        configured = os.environ.get("CODEX_CONTEXT_STATE_DIR")
    elif provider == "agy":
        configured = os.environ.get("AGY_CONTEXT_STATE_DIR")
    else:
        return None
    if configured:
        return configured
    cache_home = os.environ.get("XDG_CACHE_HOME", os.path.expanduser("~/.cache"))
    return os.path.join(cache_home, provider, "contexts")


def _agy_extract_user_request(text):
    if not isinstance(text, str):
        return None
    match = re.search(r"<USER_REQUEST>\s*(.*?)\s*</USER_REQUEST>", text, re.DOTALL)
    extracted = match.group(1) if match else text
    extracted = extracted.strip()
    return extracted or None


def _agy_read_full_content(transcript_path, line_index, step_index):
    full_path = transcript_path.with_name("transcript_full.jsonl")
    if not full_path.is_file():
        return None
    try:
        with full_path.open("r", encoding="utf-8", errors="replace") as stream:
            for idx, line in enumerate(stream):
                if idx != line_index:
                    continue
                obj = json.loads(line)
                if not isinstance(obj, dict):
                    return None
                if step_index is not None and obj.get("step_index") not in (None, step_index):
                    return None
                content = obj.get("content")
                return content if isinstance(content, str) else None
    except (OSError, ValueError, TypeError):
        return None
    return None


def _agy_transcript_context(transcript_path):
    if not isinstance(transcript_path, str) or not transcript_path:
        return None, None, None
    path = Path(transcript_path).expanduser()
    last_user = None
    last_assistant = None
    try:
        with path.open("r", encoding="utf-8", errors="replace") as stream:
            for idx, line in enumerate(stream):
                line = line.strip()
                if not line:
                    continue
                try:
                    obj = json.loads(line)
                except ValueError:
                    continue
                if not isinstance(obj, dict):
                    continue
                entry_type = obj.get("type")
                content = obj.get("content")
                if not isinstance(content, str) or not content.strip():
                    continue
                if entry_type == "USER_INPUT" and obj.get("source") in (None, "USER_EXPLICIT"):
                    last_user = (idx, obj)
                elif entry_type == "PLANNER_RESPONSE":
                    last_assistant = (idx, obj)
    except OSError:
        return None, None, None

    def resolve_content(entry):
        if entry is None:
            return None
        idx, obj = entry
        content = obj.get("content")
        truncated = obj.get("truncated_fields")
        if isinstance(truncated, list) and "content" in truncated:
            full_content = _agy_read_full_content(path, idx, obj.get("step_index"))
            if isinstance(full_content, str) and full_content.strip():
                content = full_content
        return content

    user_text = _agy_extract_user_request(resolve_content(last_user))
    assistant_raw = resolve_content(last_assistant)
    assistant_text = assistant_raw.strip() if isinstance(assistant_raw, str) and assistant_raw.strip() else None
    reply = agy_completion.reply_id(last_assistant[1]) if last_assistant else None
    return _bounded_context_text(user_text), _bounded_context_text(assistant_text), reply


def _agy_turn_id(event):
    # agy can reuse executionNum on consecutive turns. The transcript position
    # distinguishes them without reading the conversation's contents.
    transcript_path = event.get("transcriptPath")
    if not isinstance(transcript_path, str) or not transcript_path:
        return None
    try:
        stat = Path(transcript_path).expanduser().stat()
    except OSError:
        return None
    return f"{stat.st_ino}:{stat.st_size}:{stat.st_mtime_ns}"


def _agy_candidate_path(state_dir, thread_id):
    return Path(state_dir) / ".completion-checks" / (thread_id + ".json")


@contextmanager
def _agy_completion_lock(candidate):
    candidate.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with candidate.with_suffix(".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        yield


def _agy_complete(state_dir, thread_id, cwd, identity, transcript, context):
    user_text, answer, reply = context
    legacy_id = _agy_turn_id({"transcriptPath": transcript})
    if reply and legacy_id:
        path = Path(state_dir) / (thread_id + ".json")
        old = _read_json_file(path) or {}
        if old.get("turn_id") == legacy_id or _acknowledged(path, legacy_id):
            return
    _notify("agy", state_dir, {
        "type": "agent-turn-complete",
        "thread_id": thread_id,
        "turn_id": reply or legacy_id,
        "cwd": cwd,
        "input_messages": user_text,
        "last_assistant_message": answer,
    }, identity)


def _agy_start_recheck(state_dir, thread_id):
    # Let AGY finish persisting its state after the Stop hook returns.
    path = _agy_candidate_path(state_dir, thread_id)
    with path.with_suffix(".worker").open("a") as lease:
        try:
            fcntl.flock(lease, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return
        fd = lease.fileno()
        subprocess.Popen(
            [sys.executable, str(Path(__file__).resolve()), "--agy-recheck", state_dir, thread_id, str(fd)],
            stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            start_new_session=True, pass_fds=(fd,),
        )


def _agy_run_recheck(state_dir, thread_id, lease_fd):
    path = _agy_candidate_path(state_dir, thread_id)
    with os.fdopen(lease_fd, "a") as lease:
        while True:
            candidate = _read_json_file(path)
            if candidate:
                _agy_finish_when_ready(state_dir, thread_id, candidate)
            with _agy_completion_lock(path):
                latest = _read_json_file(path)
                if latest and latest != candidate:
                    continue
                # Release under the same lock used to publish candidates so a
                # Stop arriving as the worker exits can start another worker.
                fcntl.flock(lease, fcntl.LOCK_UN)
                return


def _agy_finish_when_ready(state_dir, thread_id, candidate):
    path = _agy_candidate_path(state_dir, thread_id)
    transcript = candidate["transcript"]
    expected = tuple(candidate["reply"])
    directory = agy_completion.data_dir(transcript, thread_id)
    if directory is None:
        return
    previously_ready = False
    for delay in AGY_RECHECK_DELAYS:
        time.sleep(delay)
        if _read_json_file(path) != candidate:
            return
        tail = agy_completion.tail_reply(transcript)
        if tail is not None and tail != expected:
            return
        ready = tail == expected and agy_completion.ready(directory, thread_id, expected[0])
        if ready and previously_ready:
            context = _agy_transcript_context(transcript)
            with _agy_completion_lock(path):
                if (_read_json_file(path) == candidate and context[2] == expected[1]
                        and agy_completion.tail_reply(transcript) == expected
                        and agy_completion.ready(directory, thread_id, expected[0])):
                    _agy_complete(state_dir, thread_id, candidate["cwd"], candidate["identity"], transcript, context)
                    path.unlink(missing_ok=True)
                    return
        previously_ready = ready


def _agy_stop_completion(state_dir, thread_id, cwd, event, identity):
    transcript = event.get("transcriptPath")
    path = _agy_candidate_path(state_dir, thread_id)
    directory = agy_completion.data_dir(transcript, thread_id)
    if event.get("fullyIdle") is True:
        candidate = _read_json_file(path)
        context = _agy_transcript_context(transcript)
        if directory is None and not path.exists():
            _agy_complete(state_dir, thread_id, cwd, identity, transcript, context)
        else:
            with _agy_completion_lock(path):
                _agy_complete(state_dir, thread_id, cwd, identity, transcript, context)
                if _read_json_file(path) == candidate:
                    path.unlink(missing_ok=True)
    elif event.get("fullyIdle") is False and directory is not None:
        root = event.get("rootConversationId")
        if root and thread_id != root:
            return
        reply = agy_completion.tail_reply(transcript)
        if reply is not None:
            with _agy_completion_lock(path):
                _atomic_write_json(path, {
                    "cwd": cwd, "identity": identity, "transcript": transcript, "reply": reply,
                    "recheck_requested_at": time.time_ns(),
                })
            _agy_start_recheck(state_dir, thread_id)


def _agy_recheck_parent(state_dir, root):
    path = _agy_candidate_path(state_dir, root)
    if not path.exists():
        return
    with _agy_completion_lock(path):
        candidate = _read_json_file(path)
        if not candidate:
            return
        candidate["recheck_requested_at"] = time.time_ns()
        _atomic_write_json(path, candidate)
    _agy_start_recheck(state_dir, root)


def _notify_agy(hook, configured_state_dir, event, identity):
    thread_id = event.get("conversationId")
    if not (_valid_thread_id(thread_id) and all(identity)):
        return
    state_dir = _state_dir("agy", configured_state_dir)
    cwd = event.get("cwd")
    if not isinstance(cwd, str):
        workspaces = event.get("workspacePaths")
        cwd = workspaces[0] if isinstance(workspaces, list) and workspaces else None

    if hook == "SessionStart":
        now = time.time()
        os.makedirs(state_dir, exist_ok=True)
        binding_path = os.path.join(state_dir, f"binding-{thread_id}.json")
        _atomic_write_json(binding_path, {
            "state_version": 3,
            "type": "session-started",
            "thread_id": thread_id,
            "provider": "agy",
            "cwd": cwd,
            "last_event_ts": now,
            "emacs_instance_id": identity[0],
            "terminal_id": identity[1],
        })
        return
    if hook in ("PreToolUse", "PostToolUse"):
        tool = event.get("toolCall")
        if not isinstance(tool, dict) or tool.get("name") != "ask_question":
            return
        request_id = tool.get("id")
        if not isinstance(request_id, str) or not request_id:
            step = event.get("stepIdx")
            if type(step) is not int:
                return
            request_id = str(step)
        _notify_question("agy", state_dir, thread_id, identity, {
            "type": "question-asked" if hook == "PreToolUse" else "question-resolved",
            "request_id": request_id,
            "cwd": cwd,
        })
    elif hook == "Stop":
        fully_idle = event.get("fullyIdle") is True
        if fully_idle:
            for path in Path(state_dir).glob(f"question-{thread_id}.*.json"):
                question = _read_json_file(path)
                if question and (
                    question.get("emacs_instance_id"), question.get("terminal_id")
                ) == identity:
                    _mark_question_resolved(path, question)

        reason = event.get("terminationReason")
        error = event.get("error")
        error = error.strip() if isinstance(error, str) else ""
        if reason not in ("NO_TOOL_CALL", "model_stop") or error:
            candidate = _agy_candidate_path(state_dir, thread_id)
            if candidate.exists():
                with _agy_completion_lock(candidate):
                    candidate.unlink(missing_ok=True)

        root = event.get("rootConversationId")
        if _valid_thread_id(root) and root != thread_id:
            _agy_recheck_parent(state_dir, root)
        if reason in ("USER_CANCELED", "CANCELED"):
            return
        if reason == "ERROR" or error:
            _notify("agy", state_dir, {
                "type": "agent-turn-failed",
                "thread_id": thread_id,
                "turn_id": _agy_turn_id(event),
                "cwd": cwd,
                "error": error or "Antigravity stopped with an execution error.",
            }, identity)
        elif reason in ("NO_TOOL_CALL", "model_stop"):
            _agy_stop_completion(state_dir, thread_id, cwd, event, identity)


def _bounded_context_text(value):
    if not isinstance(value, str):
        return None
    if len(value) <= CONTEXT_MESSAGE_MAX_CHARS:
        return value

    remaining = CONTEXT_MESSAGE_MAX_CHARS - len(CONTEXT_TRUNCATION_MARKER)
    head = remaining // 2
    tail = remaining - head
    return value[:head] + CONTEXT_TRUNCATION_MARKER + value[-tail:]


def _last_user_message(value):
    if isinstance(value, str):
        return _bounded_context_text(value)
    if not isinstance(value, list):
        return None

    for message in reversed(value):
        if isinstance(message, str):
            return _bounded_context_text(message)
        if isinstance(message, dict):
            for key in ("text", "content", "message"):
                text = message.get(key)
                if isinstance(text, str):
                    return _bounded_context_text(text)
    return None


def _notify(provider, state_dir, event, identity):
    question = event.get("type") in ("question-asked", "question-resolved")
    failed = provider == "agy" and event.get("type") == "agent-turn-failed"
    if not (question or failed or _is_turn_complete(event)):
        return 0

    thread_id = _pick_any(
        event,
        "thread_id",
        "threadId",
        "thread-id",
        "session_id",
        "sessionId",
        "sessionID",
        "id",
    )
    if not thread_id or (failed and not _valid_thread_id(thread_id)):
        return 0

    if question:
        _notify_question(provider, state_dir, thread_id, identity, event)
        return 0

    emacs_instance_id, terminal_id = identity
    os.makedirs(state_dir, exist_ok=True)

    # A later successful turn can arrive before the user sees the failure.
    filename = f"failure-{thread_id}.json" if failed else f"{thread_id}.json"
    path = os.path.join(state_dir, filename)
    now = time.time()
    pending_since = now
    old = _read_json_file(path)
    if old:
        try:
            pending_since = float(old.get("pending_since", pending_since))
        except (TypeError, ValueError):
            pass
        # A shared app-server invokes this hook without a terminal-specific
        # environment.  If its per-TUI proxy already associated this thread
        # with an Emacs terminal, retain that exact association rather than
        # replacing it with null values.
        if not emacs_instance_id:
            old_emacs_instance_id = old.get("emacs_instance_id")
            old_terminal_id = old.get("terminal_id")
            if isinstance(old_emacs_instance_id, str) and isinstance(old_terminal_id, str):
                emacs_instance_id = old_emacs_instance_id
                terminal_id = old_terminal_id

    turn_id = _pick_any(event, "turn_id", "turnId", "turn-id")
    input_messages = _pick_any(
        event,
        "input_messages",
        "inputMessages",
        "input-messages",
    )
    data = {
        "state_version": 3,
        "thread_id": thread_id,
        "provider": provider,
        "turn_id": turn_id,
        "cwd": _pick_any(
            event,
            "cwd",
            "working_directory",
            "working-directory",
            "workingDirectory",
            "path",
        ),
        "last_assistant_message": _bounded_context_text(
            _pick_any(
                event,
                "last_assistant_message",
                "lastAssistantMessage",
                "last-assistant-message",
                "assistant_message",
                "assistantMessage",
                "message",
            )
        ),
        "pending_since": pending_since,
        "last_event_ts": now,
        "type": _pick_any(event, "type", "event_type", "eventType"),
        "emacs_instance_id": emacs_instance_id,
        "terminal_id": terminal_id,
    }
    if failed:
        data["error"] = _bounded_context_text(event.get("error"))

    # Attention files are deliberately deleted once Emacs displays their
    # thread.  Keep a separate per-thread record so integrations such as voice
    # follow-ups also include turns completed by mobile clients.
    context_dir = _context_dir(provider)
    if not failed and context_dir and (provider == "codex" or data.get("last_assistant_message")):
        context_path = os.path.join(context_dir, f"{thread_id}.json")
        context_old = _read_json_file(context_path)
        context_data = {
            **data,
            "context_version": 3,
            "last_user_message": _last_user_message(input_messages),
        }
        if (
            not isinstance(context_old, dict)
            or context_old.get("context_version") != 3
            or not _same_turn(context_old, context_data)
        ):
            _atomic_write_json(context_path, context_data)

    # Emacs removes pending files after viewing a turn, but keeps read receipts
    # separately so a late duplicate cannot recreate an already-read alert.
    if _acknowledged(path, turn_id):
        return 0

    # Hooks can deliver the same turn notification more than once.
    # Avoid rewriting the file in that case: besides needless I/O, every replace
    # wakes Emacs' file watcher.  A missing turn id is not safe to deduplicate.
    if (
        isinstance(old, dict)
        and old.get("state_version") == 3
        and _same_turn(old, data)
    ):
        return 0

    _atomic_write_json(path, data)
    return 0


def main():
    if len(sys.argv) == 5 and sys.argv[1] == "--agy-recheck" and _valid_thread_id(sys.argv[3]):
        _agy_run_recheck(sys.argv[2], sys.argv[3], int(sys.argv[4]))
        return 0
    provider, configured_state_dir, payload_arg, provider_explicit = _parse_args()
    payload = _read_payload(payload_arg)
    try:
        event = json.loads(payload)
    except json.JSONDecodeError:
        return 0
    if not isinstance(event, dict):
        return 0

    identity = (
        os.environ.get("CODEX_ATTN_EMACS_INSTANCE_ID"),
        os.environ.get("CODEX_ATTN_TERMINAL_ID"),
    )
    hook = event.get("hookEventName")
    if provider == "agy" and hook in ("SessionStart", "PreToolUse", "PostToolUse", "Stop"):
        try:
            _notify_agy(hook, configured_state_dir, event, identity)
        except OSError as error:
            print(f"codex-attn: {error}", file=sys.stderr)
        print("{}" if hook in ("PostToolUse", "SessionStart") else '{"decision":"allow"}')
        return 0

    if not provider_explicit:
        hook_source = _pick_any(event, "hook_source", "hookSource")
        event_provider = _pick_any(event, "provider", "source")
        if isinstance(hook_source, str) and hook_source.strip().lower() == "opencode-plugin":
            provider = "opencode"
        elif isinstance(event_provider, str):
            provider = _normalize_provider(event_provider)

    _debug_log(provider, payload, event)
    return _notify(provider, _state_dir(provider, configured_state_dir), event, identity)


if __name__ == "__main__":
    raise SystemExit(main())
