#!/usr/bin/env python3
"""Aggregate spoken vs. written agent input metrics for Emacs Whisper + Codex/Antigravity."""

from __future__ import annotations

import argparse
import dataclasses
import datetime as dt
import hashlib
import json
import os
import re
import sys
from collections import defaultdict
from pathlib import Path
from typing import Any

WS_RE = re.compile(r"[ \t\r\n]+")
EXACT_MATCH_WINDOW_SECONDS = 3600.0
PROXIMITY_MATCH_WINDOW_SECONDS = 300.0
CLOCK_SKEW_SECONDS = 10.0


def normalize_text(text: str) -> str:
    return WS_RE.sub(" ", text).strip()


def text_sha256(text: str) -> str:
    norm = normalize_text(text)
    if not norm:
        return ""
    return hashlib.sha256(norm.encode("utf-8")).hexdigest()


def count_words(text: str) -> int:
    norm = normalize_text(text)
    return len(norm.split(" ")) if norm else 0


def count_chars(text: str) -> int:
    return len(text.strip())


def format_duration(seconds: float) -> str:
    total = int(round(max(0.0, seconds)))
    hours, rem = divmod(total, 3600)
    minutes, secs = divmod(rem, 60)
    if hours > 0:
        return f"{hours}h {minutes:02d}m {secs:02d}s"
    if minutes > 0:
        return f"{minutes}m {secs:02d}s"
    return f"{secs}s"


def format_pct(part: float, total: float) -> str:
    if total <= 0:
        return "   -"
    return f"{(100.0 * part / total):5.1f}%"


def local_date(ts: float) -> str:
    return dt.datetime.fromtimestamp(ts).astimezone().strftime("%Y-%m-%d")


def local_timestamp(ts: float) -> str:
    return dt.datetime.fromtimestamp(ts).astimezone().strftime("%Y-%m-%d %H:%M")


@dataclasses.dataclass
class HistoryPrompt:
    provider: str
    ts: float
    words: int
    chars: int
    text_hash: str
    thread_id: str | None = None


@dataclasses.dataclass
class VoiceEvent:
    ts: float
    source: str
    provider: str
    thread_id: str | None
    delivered: bool
    submitted: bool
    translated: bool
    recording_seconds: float | None
    spoken_chars: int
    spoken_words: int
    chars: int
    words: int
    text_hash: str


def _parse_ts(value: Any) -> float | None:
    if not isinstance(value, (int, float)):
        return None
    ts = float(value)
    if ts >= 100_000_000_000:
        ts /= 1000.0
    return ts


def load_events(path: Path) -> tuple[float | None, list[VoiceEvent]]:
    tracking_started: float | None = None
    events: list[VoiceEvent] = []
    if not path.is_file():
        return tracking_started, events
    with path.open("r", encoding="utf-8", errors="replace") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                obj = json.loads(line)
            except ValueError:
                continue
            if not isinstance(obj, dict):
                continue
            ts = _parse_ts(obj.get("ts"))
            if ts is None:
                continue
            ev_type = obj.get("event")
            if ev_type == "tracking_started":
                if tracking_started is None or ts < tracking_started:
                    tracking_started = ts
                continue
            if ev_type not in (None, "dictation"):
                continue
            if tracking_started is None or ts < tracking_started:
                tracking_started = ts
            rec = obj.get("recording_seconds")
            rec_val = float(rec) if isinstance(rec, (int, float)) and rec >= 0 else None
            events.append(
                VoiceEvent(
                    ts=ts,
                    source=str(obj.get("source") or "whisper"),
                    provider=str(obj.get("provider") or "other").lower(),
                    thread_id=obj.get("thread_id") if isinstance(obj.get("thread_id"), str) else None,
                    delivered=bool(obj.get("delivered", True)),
                    submitted=bool(obj.get("submitted", False)),
                    translated=bool(obj.get("translated", False)),
                    recording_seconds=rec_val,
                    spoken_chars=int(obj.get("spoken_chars") or 0),
                    spoken_words=int(obj.get("spoken_words") or 0),
                    chars=int(obj.get("chars") or 0),
                    words=int(obj.get("words") or 0),
                    text_hash=str(obj.get("text_sha256") or ""),
                )
            )
    events.sort(key=lambda e: e.ts)
    return tracking_started, events


def load_codex_history(path: Path) -> tuple[list[HistoryPrompt], int]:
    prompts: list[HistoryPrompt] = []
    slash_count = 0
    if not path.is_file():
        return prompts, slash_count
    with path.open("r", encoding="utf-8", errors="replace") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                obj = json.loads(line)
            except ValueError:
                continue
            if not isinstance(obj, dict):
                continue
            text = obj.get("text")
            ts = _parse_ts(obj.get("ts"))
            if not isinstance(text, str) or ts is None:
                continue
            stripped = text.strip()
            if not stripped:
                continue
            if stripped.startswith("/"):
                slash_count += 1
                continue
            sid = obj.get("session_id")
            prompts.append(
                HistoryPrompt(
                    provider="codex",
                    ts=ts,
                    words=count_words(stripped),
                    chars=count_chars(stripped),
                    text_hash=text_sha256(stripped),
                    thread_id=sid if isinstance(sid, str) and sid else None,
                )
            )
    prompts.sort(key=lambda p: p.ts)
    return prompts, slash_count


def load_agy_history(path: Path) -> tuple[list[HistoryPrompt], int]:
    prompts: list[HistoryPrompt] = []
    slash_count = 0
    if not path.is_file():
        return prompts, slash_count
    with path.open("r", encoding="utf-8", errors="replace") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                obj = json.loads(line)
            except ValueError:
                continue
            if not isinstance(obj, dict):
                continue
            text = obj.get("display")
            ts = _parse_ts(obj.get("timestamp"))
            if not isinstance(text, str) or ts is None:
                continue
            stripped = text.strip()
            if not stripped:
                continue
            if obj.get("type") == "slash_command" or stripped.startswith("/"):
                slash_count += 1
                continue
            cid = obj.get("conversationId")
            prompts.append(
                HistoryPrompt(
                    provider="agy",
                    ts=ts,
                    words=count_words(stripped),
                    chars=count_chars(stripped),
                    text_hash=text_sha256(stripped),
                    thread_id=cid if isinstance(cid, str) and cid else None,
                )
            )
    prompts.sort(key=lambda p: p.ts)
    return prompts, slash_count


def compute_window(range_name: str, now_ts: float, tracking_started: float | None) -> tuple[float, float, bool]:
    now_local = dt.datetime.fromtimestamp(now_ts).astimezone()
    midnight = now_local.replace(hour=0, minute=0, second=0, microsecond=0)
    if range_name == "today":
        start_ts = midnight.timestamp()
    elif range_name == "7d":
        start_ts = (midnight - dt.timedelta(days=6)).timestamp()
    elif range_name == "30d":
        start_ts = (midnight - dt.timedelta(days=29)).timestamp()
    elif range_name == "since":
        start_ts = tracking_started if tracking_started is not None else midnight.timestamp()
    elif range_name == "all":
        start_ts = 0.0
    else:
        raise ValueError(f"Unsupported range: {range_name}")

    clamped = False
    if range_name in ("today", "7d", "30d") and tracking_started is not None:
        if tracking_started > start_ts:
            start_ts = tracking_started
            clamped = True
    return start_ts, now_ts, clamped


def match_provider(
    prompts: list[HistoryPrompt],
    voice_events: list[VoiceEvent],
) -> dict[str, Any]:
    """Match delivered voice events against submitted history prompts for one provider."""
    matchable_events = [
        ev for ev in voice_events if ev.delivered and ev.source != "codex-chatty"
    ]
    used_prompts: set[int] = set()
    used_events: set[int] = set()
    prompt_voice_words: dict[int, int] = {}
    prompt_voice_chars: dict[int, int] = {}
    prompt_kind: dict[int, str] = {}

    # Pass 1: exact text_sha256 match within window (prefer matching thread_id).
    hash_to_prompts: dict[str, list[int]] = defaultdict(list)
    for idx, prompt in enumerate(prompts):
        if prompt.text_hash:
            hash_to_prompts[prompt.text_hash].append(idx)

    for ev_idx, ev in enumerate(matchable_events):
        if not ev.text_hash:
            continue
        candidates = hash_to_prompts.get(ev.text_hash, [])
        best_idx: int | None = None
        best_rank: tuple[int, float] | None = None
        for p_idx in candidates:
            if p_idx in used_prompts:
                continue
            prompt = prompts[p_idx]
            delta = prompt.ts - ev.ts
            if delta < -CLOCK_SKEW_SECONDS or delta > EXACT_MATCH_WINDOW_SECONDS:
                continue
            thread_mismatch = (
                1
                if (ev.thread_id and prompt.thread_id and ev.thread_id != prompt.thread_id)
                else 0
            )
            thread_exact = (
                0
                if (ev.thread_id and prompt.thread_id and ev.thread_id == prompt.thread_id)
                else 1
            )
            if thread_mismatch:
                continue
            rank = (thread_exact, abs(delta))
            if best_rank is None or rank < best_rank:
                best_rank = rank
                best_idx = p_idx
        if best_idx is not None:
            used_prompts.add(best_idx)
            used_events.add(ev_idx)
            prompt = prompts[best_idx]
            prompt_kind[best_idx] = "voice"
            prompt_voice_words[best_idx] = prompt.words
            prompt_voice_chars[best_idx] = prompt.chars

    # Pass 2: proximity/thread match for edited review or multi-chunk direct Whisper.
    attached_events: dict[int, list[int]] = defaultdict(list)
    for ev_idx, ev in enumerate(matchable_events):
        if ev_idx in used_events:
            continue
        best_idx = None
        best_rank = None
        for p_idx, prompt in enumerate(prompts):
            if p_idx in used_prompts:
                continue
            delta = prompt.ts - ev.ts
            if delta < -CLOCK_SKEW_SECONDS or delta > PROXIMITY_MATCH_WINDOW_SECONDS:
                continue
            if ev.thread_id and prompt.thread_id and ev.thread_id != prompt.thread_id:
                continue
            thread_exact = (
                0
                if (ev.thread_id and prompt.thread_id and ev.thread_id == prompt.thread_id)
                else 1
            )
            rank = (thread_exact, abs(delta))
            if best_rank is None or rank < best_rank:
                best_rank = rank
                best_idx = p_idx
        if best_idx is not None:
            used_events.add(ev_idx)
            attached_events[best_idx].append(ev_idx)

    for p_idx, ev_indices in attached_events.items():
        used_prompts.add(p_idx)
        prompt = prompts[p_idx]
        v_words = min(prompt.words, sum(matchable_events[i].words for i in ev_indices))
        v_chars = min(prompt.chars, sum(matchable_events[i].chars for i in ev_indices))
        prompt_kind[p_idx] = "voice_edited"
        prompt_voice_words[p_idx] = v_words
        prompt_voice_chars[p_idx] = v_chars

    prompts_voice_exact = 0
    prompts_voice_edited = 0
    prompts_typed = 0
    words_voice = 0
    words_typed = 0
    chars_voice = 0
    chars_typed = 0

    daily: dict[str, dict[str, float]] = defaultdict(
        lambda: {
            "prompts_voice": 0,
            "prompts_total": 0,
            "words_voice": 0,
            "words_total": 0,
            "recording_seconds": 0.0,
        }
    )

    for p_idx, prompt in enumerate(prompts):
        day = local_date(prompt.ts)
        kind = prompt_kind.get(p_idx, "typed")
        vw = prompt_voice_words.get(p_idx, 0)
        vc = prompt_voice_chars.get(p_idx, 0)
        tw = max(0, prompt.words - vw)
        tc = max(0, prompt.chars - vc)
        if kind == "voice":
            prompts_voice_exact += 1
        elif kind == "voice_edited":
            prompts_voice_edited += 1
        else:
            prompts_typed += 1
        words_voice += vw
        words_typed += tw
        chars_voice += vc
        chars_typed += tc

        d = daily[day]
        d["prompts_total"] += 1
        if kind != "typed":
            d["prompts_voice"] += 1
        d["words_total"] += prompt.words
        d["words_voice"] += vw

    for ev in voice_events:
        if ev.recording_seconds is not None:
            daily[local_date(ev.ts)]["recording_seconds"] += ev.recording_seconds

    unmatched_delivered = len(matchable_events) - len(used_events)
    unsubmitted_failed = sum(1 for ev in voice_events if not ev.delivered)
    chatty_count = sum(1 for ev in voice_events if ev.source == "codex-chatty")
    recording_seconds = sum(
        ev.recording_seconds for ev in voice_events if ev.recording_seconds is not None
    )

    return {
        "prompts_total": len(prompts),
        "prompts_voice": prompts_voice_exact + prompts_voice_edited,
        "prompts_voice_exact": prompts_voice_exact,
        "prompts_voice_edited": prompts_voice_edited,
        "prompts_typed": prompts_typed,
        "words_total": words_voice + words_typed,
        "words_voice": words_voice,
        "words_typed": words_typed,
        "chars_total": chars_voice + chars_typed,
        "chars_voice": chars_voice,
        "chars_typed": chars_typed,
        "dictations_total": len(voice_events),
        "dictations_unmatched": unmatched_delivered,
        "dictations_not_delivered": unsubmitted_failed,
        "chatty_utterances": chatty_count,
        "recording_seconds": round(recording_seconds, 1),
        "spoken_words_raw": sum(ev.spoken_words for ev in voice_events),
        "daily": dict(daily),
    }


def build_report(
    events_path: Path,
    codex_history_path: Path,
    agy_history_path: Path,
    range_name: str,
    now_ts: float,
) -> dict[str, Any]:
    tracking_started, all_events = load_events(events_path)
    start_ts, end_ts, clamped = compute_window(range_name, now_ts, tracking_started)

    codex_all, codex_slash_all = load_codex_history(codex_history_path)
    agy_all, agy_slash_all = load_agy_history(agy_history_path)

    codex_prompts = [p for p in codex_all if start_ts <= p.ts <= end_ts]
    agy_prompts = [p for p in agy_all if start_ts <= p.ts <= end_ts]
    window_events = [e for e in all_events if start_ts <= e.ts <= end_ts]

    codex_events = [e for e in window_events if e.provider == "codex"]
    agy_events = [e for e in window_events if e.provider == "agy"]
    other_events = [e for e in window_events if e.provider not in ("codex", "agy")]

    codex_stats = match_provider(codex_prompts, codex_events)
    agy_stats = match_provider(agy_prompts, agy_events)

    combined = {
        key: codex_stats[key] + agy_stats[key]
        for key in (
            "prompts_total",
            "prompts_voice",
            "prompts_voice_exact",
            "prompts_voice_edited",
            "prompts_typed",
            "words_total",
            "words_voice",
            "words_typed",
            "chars_total",
            "chars_voice",
            "chars_typed",
            "dictations_total",
            "dictations_unmatched",
            "dictations_not_delivered",
            "chatty_utterances",
            "spoken_words_raw",
        )
    }
    combined["recording_seconds"] = round(
        codex_stats["recording_seconds"] + agy_stats["recording_seconds"], 1
    )

    by_source: dict[str, dict[str, Any]] = {}
    for ev in window_events:
        bucket = f"{ev.source} ({ev.provider})"
        entry = by_source.setdefault(
            bucket,
            {
                "count": 0,
                "spoken_words": 0,
                "delivered_words": 0,
                "recording_seconds": 0.0,
                "timed_spoken_words": 0,
            },
        )
        entry["count"] += 1
        entry["spoken_words"] += ev.spoken_words
        entry["delivered_words"] += ev.words
        if ev.recording_seconds is not None:
            entry["recording_seconds"] += ev.recording_seconds
            entry["timed_spoken_words"] += ev.spoken_words

    all_days = sorted(
        set(codex_stats["daily"].keys())
        | set(agy_stats["daily"].keys())
        | {local_date(ev.ts) for ev in other_events},
        reverse=True,
    )
    daily_rows = []
    for day in all_days[:14]:
        c = codex_stats["daily"].get(day, {})
        a = agy_stats["daily"].get(day, {})
        other_sec = sum(
            ev.recording_seconds
            for ev in other_events
            if local_date(ev.ts) == day and ev.recording_seconds is not None
        )
        daily_rows.append(
            {
                "date": day,
                "codex_voice_prompts": int(c.get("prompts_voice", 0)),
                "codex_total_prompts": int(c.get("prompts_total", 0)),
                "codex_voice_words": int(c.get("words_voice", 0)),
                "codex_total_words": int(c.get("words_total", 0)),
                "agy_voice_prompts": int(a.get("prompts_voice", 0)),
                "agy_total_prompts": int(a.get("prompts_total", 0)),
                "agy_voice_words": int(a.get("words_voice", 0)),
                "agy_total_words": int(a.get("words_total", 0)),
                "recording_seconds": round(
                    float(c.get("recording_seconds", 0.0))
                    + float(a.get("recording_seconds", 0.0))
                    + other_sec,
                    1,
                ),
            }
        )

    return {
        "range": range_name,
        "window_start": start_ts,
        "window_end": end_ts,
        "tracking_started": tracking_started,
        "clamped_to_tracking_start": clamped,
        "events_file": str(events_path),
        "events_file_exists": events_path.is_file(),
        "codex": codex_stats,
        "agy": agy_stats,
        "combined": combined,
        "other_whisper": {
            "count": len(other_events),
            "spoken_words": sum(e.spoken_words for e in other_events),
            "words": sum(e.words for e in other_events),
            "chars": sum(e.chars for e in other_events),
            "recording_seconds": round(
                sum(e.recording_seconds for e in other_events if e.recording_seconds is not None),
                1,
            ),
        },
        "by_source": by_source,
        "daily": daily_rows,
        "slash_commands_excluded": {
            "codex_all_history": codex_slash_all,
            "agy_all_history": agy_slash_all,
        },
    }


def render_text(report: dict[str, Any]) -> str:
    lines: list[str] = []
    lines.append("Spoken vs. Written Agent Input Metrics")
    lines.append("=" * 72)

    tracking_started = report["tracking_started"]
    start_str = (
        local_timestamp(report["window_start"])
        if report["window_start"] > 0
        else "beginning of history"
    )
    end_str = local_timestamp(report["window_end"])
    lines.append(f"Range:           {report['range']} ({start_str} -> {end_str})")
    if tracking_started is not None:
        lines.append(f"Tracking since:  {local_timestamp(tracking_started)}")
    else:
        lines.append(f"Tracking since:  not started yet ({report['events_file']})")
    if report["clamped_to_tracking_start"]:
        lines.append(
            "Note:            Window clamped to tracking start so pre-tracking prompts aren't counted as typed."
        )
    if report["range"] == "all" and tracking_started is not None:
        lines.append(
            "Note:            'all' includes prompts from before voice tracking started."
        )

    lines.append("")
    lines.append("1. Agent Prompts (Spoken vs. Written)")
    lines.append("-" * 72)
    lines.append(
        f"{'Agent':<13} {'Voice':>7} {'Typed':>7} {'Total':>7} {'%Voice':>7}   "
        f"{'V.Words':>8} {'T.Words':>8} {'%Words':>7}"
    )
    for label, key in (("Codex", "codex"), ("Antigravity", "agy"), ("Total", "combined")):
        s = report[key]
        lines.append(
            f"{label:<13} {s['prompts_voice']:>7d} {s['prompts_typed']:>7d} "
            f"{s['prompts_total']:>7d} {format_pct(s['prompts_voice'], s['prompts_total']):>7}   "
            f"{s['words_voice']:>8d} {s['words_typed']:>8d} "
            f"{format_pct(s['words_voice'], s['words_total']):>7}"
        )

    lines.append("")
    lines.append("2. Characters & Speaking Time (Agents)")
    lines.append("-" * 72)
    lines.append(
        f"{'Agent':<13} {'V.Chars':>9} {'T.Chars':>9} {'%Chars':>7}   "
        f"{'Dictations':>10} {'Speak Time':>11} {'Raw Words':>10}"
    )
    for label, key in (("Codex", "codex"), ("Antigravity", "agy"), ("Total", "combined")):
        s = report[key]
        lines.append(
            f"{label:<13} {s['chars_voice']:>9d} {s['chars_typed']:>9d} "
            f"{format_pct(s['chars_voice'], s['chars_total']):>7}   "
            f"{s['dictations_total']:>10d} {format_duration(s['recording_seconds']):>11} "
            f"{s['spoken_words_raw']:>10d}"
        )

    notes: list[str] = []
    comb = report["combined"]
    if comb["prompts_voice_edited"] > 0:
        notes.append(
            f"Voice-assisted/edited prompts matched by thread/time: {comb['prompts_voice_edited']}"
        )
    if comb["dictations_unmatched"] > 0:
        notes.append(
            f"Agent dictations not matched to a submitted prompt (cleared/pending): {comb['dictations_unmatched']}"
        )
    if comb["chatty_utterances"] > 0:
        notes.append(f"Codex Chatty utterances: {comb['chatty_utterances']}")
    other = report["other_whisper"]
    if other["count"] > 0:
        notes.append(
            f"Non-agent Whisper dictations: {other['count']} "
            f"({other['words']} words, {format_duration(other['recording_seconds'])})"
        )
    if notes:
        lines.append("")
        for note in notes:
            lines.append(f"  * {note}")

    section = 3
    if report["by_source"]:
        lines.append("")
        lines.append(f"{section}. Whisper Breakdown by Source")
        section += 1
        lines.append("-" * 72)
        lines.append(
            f"{'Source (Target)':<28} {'Count':>6} {'Spoken W':>9} {'Sent W':>9} {'Time':>10} {'WPM':>6}"
        )
        for bucket in sorted(report["by_source"].keys()):
            b = report["by_source"][bucket]
            sec = b["recording_seconds"]
            wpm = f"{(b['timed_spoken_words'] / (sec / 60.0)):5.0f}" if sec >= 3.0 else "    -"
            lines.append(
                f"{bucket:<28} {b['count']:>6d} {b['spoken_words']:>9d} "
                f"{b['delivered_words']:>9d} {format_duration(sec):>10} {wpm:>6}"
            )

    if report["daily"]:
        lines.append("")
        lines.append(f"{section}. Daily Breakdown (up to 14 active days)")
        lines.append("-" * 72)
        lines.append(
            f"{'Date':<11} {'Codex (V/Tot)':>14} {'%Words':>7}   "
            f"{'Agy (V/Tot)':>12} {'%Words':>7}   {'Speak Time':>10}"
        )
        for row in report["daily"]:
            c_pair = f"{row['codex_voice_prompts']}/{row['codex_total_prompts']}"
            a_pair = f"{row['agy_voice_prompts']}/{row['agy_total_prompts']}"
            lines.append(
                f"{row['date']:<11} {c_pair:>14} "
                f"{format_pct(row['codex_voice_words'], row['codex_total_words']):>7}   "
                f"{a_pair:>12} "
                f"{format_pct(row['agy_voice_words'], row['agy_total_words']):>7}   "
                f"{format_duration(row['recording_seconds']):>10}"
            )

    lines.append("")
    lines.append(
        "Slash commands (e.g. /compact, /model) are excluded from spoken-vs-written totals."
    )
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    default_events = Path(__file__).resolve().parent.parent / ".cache/voice-metrics/events.jsonl"
    default_codex = Path(os.environ.get("CODEX_HOME") or (Path.home() / ".codex")) / "history.jsonl"
    default_agy = Path.home() / ".gemini/antigravity-cli/history.jsonl"

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--events", type=Path, default=default_events)
    parser.add_argument("--codex-history", type=Path, default=default_codex)
    parser.add_argument("--agy-history", type=Path, default=default_agy)
    parser.add_argument(
        "--range",
        choices=("today", "7d", "30d", "since", "all"),
        default="since",
    )
    parser.add_argument("--now", type=float, default=None)
    parser.add_argument("--json", action="store_true", dest="as_json")
    args = parser.parse_args(argv)

    now_ts = args.now if args.now is not None else dt.datetime.now().timestamp()
    report = build_report(
        events_path=args.events.expanduser(),
        codex_history_path=args.codex_history.expanduser(),
        agy_history_path=args.agy_history.expanduser(),
        range_name=args.range,
        now_ts=now_ts,
    )
    if args.as_json:
        print(json.dumps(report, indent=2, sort_keys=True))
    else:
        sys.stdout.write(render_text(report))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
