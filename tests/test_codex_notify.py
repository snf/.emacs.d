#!/usr/bin/env python3
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest


SCRIPT = Path(__file__).resolve().parents[1] / "codex-notify.py"


class CodexNotifyTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.state_dir = Path(self.tmp.name) / "attention"
        self.context_dir = Path(self.tmp.name) / "contexts"
        self.agy_context_dir = Path(self.tmp.name) / "agy-contexts"
        self.env = os.environ.copy()
        self.env.update(
            {
                "CODEX_ATTN_STATE_DIR": str(self.state_dir),
                "CODEX_CONTEXT_STATE_DIR": str(self.context_dir),
                "AGY_CONTEXT_STATE_DIR": str(self.agy_context_dir),
                "CODEX_ATTN_EMACS_INSTANCE_ID": "emacs-1",
                "CODEX_ATTN_TERMINAL_ID": "terminal-1",
            }
        )

    def tearDown(self):
        self.tmp.cleanup()

    def notify(self, event, env=None):
        subprocess.run(
            [sys.executable, str(SCRIPT), json.dumps(event)],
            check=True,
            env=env or self.env,
        )

    def read(self, thread="thread-1"):
        return json.loads((self.state_dir / f"{thread}.json").read_text())

    def read_context(self, thread="thread-1"):
        return json.loads((self.context_dir / f"{thread}.json").read_text())

    def agy_hook(self, name, **fields):
        payload = {"hookEventName": name, "conversationId": "agy-conversation", **fields}
        result = subprocess.check_output(
            [sys.executable, str(SCRIPT), "--provider", "agy"],
            input=json.dumps(payload), env=self.env, text=True,
        )
        return json.loads(result)

    def test_agy_question_resolution_keeps_unread_alert_and_visit_blocks_replay(self):
        fields = {
            "toolCall": {"name": "ask_question", "id": "call-1", "args": {"questions": [{"question": "Pick one"}]}},
            "stepIdx": 0,
            "workspacePaths": ["/tmp/project"],
        }
        self.assertEqual(self.agy_hook("PreToolUse", **fields), {"decision": "allow"})
        question, = self.state_dir.glob("question-*.json")
        unread = json.loads(question.read_text())
        self.assertEqual(unread["thread_id"], "agy-conversation")
        self.assertEqual(unread["request_id"], "call-1")
        self.assertEqual(unread["provider"], "agy")
        self.assertEqual(unread["cwd"], "/tmp/project")
        self.assertNotIn("questions", unread)
        self.assertEqual(self.agy_hook("PostToolUse", **fields), {})
        resolved = json.loads(question.read_text())
        self.assertEqual(resolved, {**unread, "question_resolved": True})

        receipts = self.state_dir / "acknowledged"
        receipts.mkdir()
        (receipts / question.name).write_text(json.dumps({"turn_ids": ["call-1"]}))
        question.unlink()
        self.agy_hook("PreToolUse", **fields)
        self.assertFalse(question.exists())
        self.agy_hook("PreToolUse", **{**fields, "toolCall": {"name": "ask_question", "id": "call-2"}})
        new_question, = self.state_dir.glob("question-*.json")
        self.assertEqual(json.loads(new_question.read_text())["request_id"], "call-2")
        self.assertFalse(self.context_dir.exists())

    def test_agy_completion_uses_transcript_progress_and_resolves_canceled_question(self):
        self.agy_hook("PreToolUse", toolCall={"name": "ask_question"}, stepIdx=2)
        self.agy_hook("Stop", fullyIdle=True, terminationReason="CANCELED")
        question, = self.state_dir.glob("question-*.json")
        self.assertEqual(json.loads(question.read_text())["request_id"], "2")
        self.assertTrue(json.loads(question.read_text())["question_resolved"])
        completion = self.state_dir / "agy-conversation.json"
        self.assertFalse(completion.exists())

        transcript = Path(self.tmp.name) / "transcript.jsonl"
        transcript.write_text("turn one\n")
        fields = {"terminationReason": "NO_TOOL_CALL", "executionNum": 0, "transcriptPath": str(transcript)}
        self.agy_hook("Stop", fullyIdle=False, **fields)
        self.assertFalse(completion.exists())
        self.agy_hook("Stop", fullyIdle=True, **fields)
        first = json.loads(completion.read_text())
        self.assertIsNotNone(first["turn_id"])
        self.agy_hook("Stop", fullyIdle=True, **fields)
        self.assertEqual(json.loads(completion.read_text()), first)
        with transcript.open("a") as stream:
            stream.write("turn two\n")
        self.agy_hook("Stop", fullyIdle=True, **fields)
        second = json.loads(completion.read_text())
        self.assertNotEqual(first["turn_id"], second["turn_id"])
        self.assertEqual(second["terminal_id"], "terminal-1")
        self.assertFalse(self.agy_context_dir.exists())

    def test_agy_failed_turn_queues_attention_without_waiting_for_idle(self):
        transcript = Path(self.tmp.name) / "transcript.jsonl"
        transcript.write_text('{"type":"PLANNER_RESPONSE","content":"Earlier reply"}\n')
        completion_fields = {"transcriptPath": str(transcript), "fullyIdle": True}
        self.agy_hook("Stop", terminationReason="NO_TOOL_CALL", **completion_fields)
        context_path = self.agy_context_dir / "agy-conversation.json"
        previous_context = context_path.read_bytes()
        with transcript.open("a") as stream:
            stream.write('{"type":"USER_INPUT","content":"Follow up"}\n')

        error = "NOT_FOUND (code 404): Requested entity was not found."
        failure_fields = {
            **completion_fields, "fullyIdle": False, "terminationReason": "ERROR",
            "error": error, "cwd": "/tmp/project",
        }
        self.agy_hook("Stop", **failure_fields)
        path = self.state_dir / "failure-agy-conversation.json"
        failure = json.loads(path.read_text())
        self.assertEqual(failure["type"], "agent-turn-failed")
        self.assertEqual(failure["error"], error)
        self.assertEqual(failure["terminal_id"], "terminal-1")
        self.assertEqual(failure["cwd"], "/tmp/project")
        self.assertEqual(context_path.read_bytes(), previous_context)
        self.agy_hook("Stop", **{**failure_fields, "fullyIdle": True})
        self.assertEqual(json.loads(path.read_text()), failure)

        self.agy_hook("Stop", terminationReason="NO_TOOL_CALL", **completion_fields)
        self.assertEqual(json.loads(path.read_text()), failure)
        self.assertEqual(self.read("agy-conversation")["type"], "agent-turn-complete")

        receipt = self.state_dir / "acknowledged" / path.name
        receipt.parent.mkdir()
        receipt.write_text(json.dumps({"turn_ids": [failure["turn_id"]]}))
        path.unlink()
        self.agy_hook("Stop", **failure_fields)
        self.assertFalse(path.exists())

    def test_agy_explicit_cancellation_does_not_queue_a_failure(self):
        self.agy_hook("Stop", fullyIdle=True, terminationReason="USER_CANCELED", error="Canceled")
        self.assertFalse(self.state_dir.exists())

    def test_agy_completion_persists_transcript_context_and_resolves_full_content(self):
        logs_dir = Path(self.tmp.name) / "logs"
        logs_dir.mkdir()
        transcript = logs_dir / "transcript.jsonl"
        transcript_full = logs_dir / "transcript_full.jsonl"
        compact_entries = [
            {
                "step_index": 0,
                "source": "USER_EXPLICIT",
                "type": "USER_INPUT",
                "content": "<USER_REQUEST>\nOlder question\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\nmeta\n</ADDITIONAL_METADATA>",
            },
            {
                "step_index": 1,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "content": "Older answer",
            },
            {
                "step_index": 2,
                "source": "USER_EXPLICIT",
                "type": "USER_INPUT",
                "content": "<USER_REQUEST>\nCompare option A and option B\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\nnow\n</ADDITIONAL_METADATA>",
            },
            {
                "step_index": 3,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "tool_calls": [{"name": "read_file", "args": {}}],
            },
            {
                "step_index": 4,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "content": "Truncated preview...",
                "truncated_fields": ["content"],
            },
        ]
        full_entries = [
            *compact_entries[:-1],
            {
                "step_index": 4,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "content": "Full recommendation: choose option A for lower latency.",
            },
        ]
        transcript.write_text("\n".join(json.dumps(e) for e in compact_entries) + "\n")
        transcript_full.write_text("\n".join(json.dumps(e) for e in full_entries) + "\n")

        self.agy_hook(
            "Stop",
            fullyIdle=True,
            terminationReason="NO_TOOL_CALL",
            transcriptPath=str(transcript),
        )
        self.assertFalse(self.context_dir.exists())
        context = json.loads((self.agy_context_dir / "agy-conversation.json").read_text())
        self.assertEqual(context["provider"], "agy")
        self.assertEqual(context["context_version"], 3)
        self.assertEqual(context["thread_id"], "agy-conversation")
        self.assertEqual(context["terminal_id"], "terminal-1")
        self.assertEqual(context["last_user_message"], "Compare option A and option B")
        self.assertEqual(
            context["last_assistant_message"],
            "Full recommendation: choose option A for lower latency.",
        )

    def test_agy_completion_bounds_long_transcript_messages(self):
        transcript = Path(self.tmp.name) / "long-transcript.jsonl"
        entries = [
            {
                "step_index": 0,
                "source": "USER_EXPLICIT",
                "type": "USER_INPUT",
                "content": f"<USER_REQUEST>\n{'U' * 30_000}\n</USER_REQUEST>",
            },
            {
                "step_index": 1,
                "source": "MODEL",
                "type": "PLANNER_RESPONSE",
                "content": "A" * 30_000,
            },
        ]
        transcript.write_text("\n".join(json.dumps(e) for e in entries) + "\n")
        self.agy_hook(
            "Stop",
            fullyIdle=True,
            terminationReason="model_stop",
            transcriptPath=str(transcript),
        )
        context = json.loads((self.agy_context_dir / "agy-conversation.json").read_text())
        self.assertEqual(len(context["last_user_message"]), 16_384)
        self.assertEqual(len(context["last_assistant_message"]), 16_384)
        self.assertIn("...[truncated]...", context["last_user_message"])
        self.assertIn("...[truncated]...", context["last_assistant_message"])

    def test_copies_required_process_identity(self):
        self.notify(
            {
                "type": "agent-turn-complete",
                "thread_id": "thread-1",
                "turn_id": "turn-1",
                "cwd": "/tmp/project",
            }
        )
        data = self.read()
        self.assertEqual(data["emacs_instance_id"], "emacs-1")
        self.assertEqual(data["terminal_id"], "terminal-1")

    def test_persists_shared_server_notifications_without_process_identity(self):
        env = self.env.copy()
        env.pop("CODEX_ATTN_EMACS_INSTANCE_ID")
        env.pop("CODEX_ATTN_TERMINAL_ID")
        self.notify(
            {
                "type": "agent-turn-complete",
                "thread_id": "thread-1",
                "turn_id": "turn-1",
            },
            env=env,
        )
        self.assertEqual(self.read()["thread_id"], "thread-1")
        self.assertIsNone(self.read()["emacs_instance_id"])
        self.assertIsNone(self.read()["terminal_id"])
        self.assertEqual(self.read_context()["thread_id"], "thread-1")

    def test_shared_server_notification_preserves_proxy_terminal_identity(self):
        self.state_dir.mkdir(parents=True)
        (self.state_dir / "thread-1.json").write_text(
            json.dumps(
                {
                    "thread_id": "thread-1",
                    "emacs_instance_id": "emacs-from-proxy",
                    "terminal_id": "terminal-from-proxy",
                    "pending_since": 1,
                }
            )
        )
        env = self.env.copy()
        env.pop("CODEX_ATTN_EMACS_INSTANCE_ID")
        env.pop("CODEX_ATTN_TERMINAL_ID")
        self.notify(
            {"type": "agent-turn-complete", "thread_id": "thread-1"},
            env=env,
        )
        data = self.read()
        self.assertEqual(data["emacs_instance_id"], "emacs-from-proxy")
        self.assertEqual(data["terminal_id"], "terminal-from-proxy")

    def test_persists_last_turn_context_by_thread(self):
        self.notify(
            {
                "type": "agent-turn-complete",
                "thread-id": "thread-1",
                "turn-id": "turn-1",
                "cwd": "/tmp/project",
                "input-messages": ["Please compare both approaches"],
                "last-assistant-message": "Which approach should I implement?",
            }
        )
        data = self.read_context()
        self.assertEqual(data["state_version"], 3)
        self.assertEqual(data["context_version"], 3)
        self.assertEqual(data["thread_id"], "thread-1")
        self.assertEqual(data["last_user_message"], "Please compare both approaches")
        self.assertNotIn("input_messages", data)
        self.assertNotIn("input_messages", self.read())
        self.assertEqual(
            data["last_assistant_message"], "Which approach should I implement?"
        )

    def test_context_messages_are_bounded_and_only_the_last_user_message_is_kept(self):
        long_assistant = "A" * 40_000
        long_user = "B" * 40_000
        self.notify(
            {
                "type": "agent-turn-complete",
                "thread-id": "thread-1",
                "turn-id": "turn-1",
                "input-messages": ["old message", long_user],
                "last-assistant-message": long_assistant,
            }
        )

        context = self.read_context()
        attention = self.read()
        self.assertEqual(len(context["last_user_message"]), 16_384)
        self.assertEqual(len(context["last_assistant_message"]), 16_384)
        self.assertEqual(len(attention["last_assistant_message"]), 16_384)
        self.assertIn("...[truncated]...", context["last_user_message"])
        self.assertNotIn("old message", context["last_user_message"])
        self.assertNotIn("input_messages", context)
        self.assertNotIn("input_messages", attention)

    def test_exact_duplicate_does_not_rewrite(self):
        event = {
            "type": "agent-turn-complete",
            "thread_id": "thread-1",
            "turn_id": "turn-1",
        }
        self.notify(event)
        path = self.state_dir / "thread-1.json"
        before = path.stat().st_mtime_ns
        context_path = self.context_dir / "thread-1.json"
        context_before = context_path.stat().st_mtime_ns
        time.sleep(0.02)
        self.notify(event)
        self.assertEqual(path.stat().st_mtime_ns, before)
        self.assertEqual(context_path.stat().st_mtime_ns, context_before)

    def test_duplicate_from_old_schema_is_rewritten_without_full_history(self):
        self.state_dir.mkdir(parents=True)
        self.context_dir.mkdir(parents=True)
        old = {
            "thread_id": "thread-1",
            "provider": "codex",
            "turn_id": "turn-1",
            "emacs_instance_id": "emacs-1",
            "terminal_id": "terminal-1",
            "input_messages": ["old", "latest"],
        }
        (self.state_dir / "thread-1.json").write_text(json.dumps(old))
        (self.context_dir / "terminal-1.json").write_text(json.dumps(old))

        self.notify(
            {
                "type": "agent-turn-complete",
                "thread_id": "thread-1",
                "turn_id": "turn-1",
                "input_messages": ["old", "latest"],
            }
        )

        attention = self.read()
        context = self.read_context()
        self.assertEqual(attention["state_version"], 3)
        self.assertEqual(context["context_version"], 3)
        self.assertEqual(context["last_user_message"], "latest")
        self.assertNotIn("input_messages", attention)
        self.assertNotIn("input_messages", context)

    def test_new_turn_preserves_pending_since(self):
        base = {
            "type": "agent-turn-complete",
            "thread_id": "thread-1",
        }
        self.notify({**base, "turn_id": "turn-1"})
        before = self.read()
        time.sleep(0.02)
        self.notify({**base, "turn_id": "turn-2"})
        after = self.read()
        self.assertEqual(after["pending_since"], before["pending_since"])
        self.assertGreater(after["last_event_ts"], before["last_event_ts"])

    def test_read_receipt_blocks_late_duplicate_after_pending_file_is_removed(self):
        event = {
            "type": "agent-turn-complete",
            "thread_id": "thread-1",
            "turn_id": "turn-1",
        }
        self.notify(event)
        receipts = self.state_dir / "acknowledged"
        receipts.mkdir()
        (receipts / "thread-1.json").write_text(json.dumps({"turn_ids": ["turn-1"]}))
        (self.state_dir / "thread-1.json").unlink()
        self.notify(event)
        self.assertFalse((self.state_dir / "thread-1.json").exists())
        self.assertEqual(self.read_context()["turn_id"], "turn-1")

        self.notify({**event, "turn_id": "turn-2"})
        self.assertEqual(self.read()["turn_id"], "turn-2")

    def test_read_receipts_do_not_suppress_a_completion_without_a_turn_id(self):
        receipts = self.state_dir / "acknowledged"
        receipts.mkdir(parents=True)
        (receipts / "thread-1.json").write_text(json.dumps({"turn_ids": ["turn-1"]}))
        self.notify({"type": "agent-turn-complete", "thread_id": "thread-1"})
        self.assertIsNone(self.read()["turn_id"])

    def test_concurrent_writers_leave_valid_json_and_no_temps(self):
        processes = []
        for number in range(12):
            event = {
                "type": "agent-turn-complete",
                "thread_id": "thread-1",
                "turn_id": f"turn-{number}",
            }
            processes.append(
                subprocess.Popen(
                    [sys.executable, str(SCRIPT), json.dumps(event)],
                    env=self.env,
                )
            )
        for process in processes:
            self.assertEqual(process.wait(), 0)
        self.assertEqual(self.read()["thread_id"], "thread-1")
        self.assertEqual(list(self.state_dir.glob("*.tmp")), [])
        self.assertEqual(self.read_context()["thread_id"], "thread-1")
        self.assertEqual(list(self.context_dir.glob("*.tmp")), [])


if __name__ == "__main__":
    unittest.main()
