"""Unit tests for lisp/voice-metrics-report.py."""

from __future__ import annotations

import importlib.util
import json
import sys
from pathlib import Path

REPORT_PATH = Path(__file__).resolve().parent.parent / "lisp" / "voice-metrics-report.py"
SPEC = importlib.util.spec_from_file_location("voice_metrics_report", REPORT_PATH)
assert SPEC and SPEC.loader
MOD = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = MOD
SPEC.loader.exec_module(MOD)


def _write_jsonl(path: Path, rows: list[dict | str]) -> None:
    lines = []
    for row in rows:
        lines.append(row if isinstance(row, str) else json.dumps(row))
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def test_exact_edited_and_typed_matching(tmp_path: Path) -> None:
    now = 1_796_860_000.0
    events = tmp_path / "events.jsonl"
    codex_hist = tmp_path / "codex.jsonl"
    agy_hist = tmp_path / "agy.jsonl"

    exact_codex_text = "Fix the race condition in the worker loop"
    exact_agy_text = "Add unit tests for the new report script"

    _write_jsonl(
        events,
        [
            {"v": 1, "event": "tracking_started", "ts": now - 3600},
            # 1. Exact codex-voice match
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 1000,
                "source": "codex-voice",
                "provider": "codex",
                "thread_id": "c-1",
                "delivered": True,
                "submitted": True,
                "recording_seconds": 8.0,
                "spoken_chars": 40,
                "spoken_words": 7,
                "chars": len(exact_codex_text),
                "words": 8,
                "text_sha256": MOD.text_sha256(exact_codex_text),
            },
            # 2. Multi-chunk direct whisper into codex (edited + combined before submit)
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 500,
                "source": "whisper",
                "provider": "codex",
                "thread_id": "c-1",
                "delivered": True,
                "submitted": False,
                "recording_seconds": 4.0,
                "spoken_chars": 15,
                "spoken_words": 3,
                "chars": 15,
                "words": 3,
                "text_sha256": MOD.text_sha256("first part here"),
            },
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 480,
                "source": "whisper",
                "provider": "codex",
                "thread_id": "c-1",
                "delivered": True,
                "submitted": False,
                "recording_seconds": 3.0,
                "spoken_chars": 12,
                "spoken_words": 2,
                "chars": 12,
                "words": 2,
                "text_sha256": MOD.text_sha256("second part"),
            },
            # 3. Exact agy codex-voice match
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 300,
                "source": "codex-voice",
                "provider": "agy",
                "thread_id": "a-1",
                "delivered": True,
                "submitted": True,
                "recording_seconds": 6.5,
                "spoken_chars": 35,
                "spoken_words": 6,
                "chars": len(exact_agy_text),
                "words": 8,
                "text_sha256": MOD.text_sha256(exact_agy_text),
            },
            # 4. Non-agent whisper (must not affect codex/agy ratios)
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 200,
                "source": "whisper",
                "provider": "other",
                "delivered": True,
                "submitted": False,
                "recording_seconds": 5.0,
                "spoken_chars": 20,
                "spoken_words": 4,
                "chars": 20,
                "words": 4,
                "text_sha256": MOD.text_sha256("personal note in org"),
            },
            # 5. Codex chatty utterance (must not distort codex history prompt count)
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 150,
                "source": "codex-chatty",
                "provider": "codex",
                "thread_id": "c-1",
                "delivered": True,
                "submitted": True,
                "recording_seconds": None,
                "spoken_chars": 18,
                "spoken_words": 3,
                "chars": 18,
                "words": 3,
                "text_sha256": MOD.text_sha256("how is it going"),
            },
        ],
    )

    _write_jsonl(
        codex_hist,
        [
            "{not valid json",
            # Pre-tracking prompt (must be excluded by 'since' and clamped '7d')
            {"session_id": "c-old", "ts": int(now - 7200), "text": "old pre-tracking prompt"},
            # Slash command (must be excluded)
            {"session_id": "c-1", "ts": int(now - 1100), "text": "/compact"},
            # Exact match to codex-voice
            {"session_id": "c-1", "ts": int(now - 998), "text": "Fix the race condition\nin the worker loop"},
            # Combined multi-chunk whisper (5 dictated words + 2 typed words = 7 words)
            {"session_id": "c-1", "ts": int(now - 460), "text": "first part here and second part extra"},
            # Purely typed prompt (4 words)
            {"session_id": "c-2", "ts": int(now - 100), "text": "please run cargo check"},
        ],
    )

    _write_jsonl(
        agy_hist,
        [
            # Slash command with type
            {
                "display": "/model",
                "timestamp": int((now - 400) * 1000),
                "conversationId": "a-1",
                "type": "slash_command",
            },
            # Exact match to agy codex-voice (ms timestamp)
            {
                "display": exact_agy_text,
                "timestamp": int((now - 295) * 1000),
                "conversationId": "a-1",
            },
            # Typed prompt (3 words)
            {
                "display": "looks good thanks",
                "timestamp": int((now - 50) * 1000),
                "conversationId": "a-1",
            },
        ],
    )

    report = MOD.build_report(events, codex_hist, agy_hist, "since", now)

    c = report["codex"]
    assert c["prompts_total"] == 3
    assert c["prompts_voice_exact"] == 1
    assert c["prompts_voice_edited"] == 1
    assert c["prompts_voice"] == 2
    assert c["prompts_typed"] == 1
    assert c["words_voice"] == 8 + 5
    assert c["words_typed"] == 2 + 4
    assert c["chatty_utterances"] == 1
    assert c["recording_seconds"] == 15.0

    a = report["agy"]
    assert a["prompts_total"] == 2
    assert a["prompts_voice_exact"] == 1
    assert a["prompts_typed"] == 1
    assert a["words_voice"] == 8
    assert a["words_typed"] == 3
    assert a["recording_seconds"] == 6.5

    assert report["other_whisper"]["count"] == 1
    assert report["other_whisper"]["words"] == 4

    # 7d range should clamp to tracking_started so pre-tracking prompt isn't counted as typed
    report_7d = MOD.build_report(events, codex_hist, agy_hist, "7d", now)
    assert report_7d["clamped_to_tracking_start"] is True
    assert report_7d["codex"]["prompts_total"] == 3

    # 'all' range includes the pre-tracking prompt
    report_all = MOD.build_report(events, codex_hist, agy_hist, "all", now)
    assert report_all["clamped_to_tracking_start"] is False
    assert report_all["codex"]["prompts_total"] == 4

    rendered = MOD.render_text(report)
    assert "Spoken vs. Written Agent Input Metrics" in rendered
    assert "Codex Chatty utterances: 1" in rendered
    assert "Non-agent Whisper dictations: 1" in rendered


def test_thread_mismatch_prevents_false_proximity_match(tmp_path: Path) -> None:
    now = 1_796_860_000.0
    events = tmp_path / "events.jsonl"
    codex_hist = tmp_path / "codex.jsonl"
    agy_hist = tmp_path / "agy.jsonl"

    _write_jsonl(
        events,
        [
            {"v": 1, "event": "tracking_started", "ts": now - 600},
            {
                "v": 1,
                "event": "dictation",
                "ts": now - 100,
                "source": "whisper",
                "provider": "codex",
                "thread_id": "thread-A",
                "delivered": True,
                "submitted": False,
                "recording_seconds": 2.0,
                "spoken_chars": 10,
                "spoken_words": 2,
                "chars": 10,
                "words": 2,
                "text_sha256": MOD.text_sha256("abandoned text"),
            },
        ],
    )
    _write_jsonl(
        codex_hist,
        [
            {"session_id": "thread-B", "ts": int(now - 90), "text": "typed in another thread"},
        ],
    )
    agy_hist.write_text("", encoding="utf-8")

    report = MOD.build_report(events, codex_hist, agy_hist, "since", now)
    assert report["codex"]["prompts_voice"] == 0
    assert report["codex"]["prompts_typed"] == 1
    assert report["codex"]["dictations_unmatched"] == 1
