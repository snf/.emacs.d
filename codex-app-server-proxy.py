#!/usr/bin/env python3
"""Relay connections from one Codex TUI and report its app-server thread id."""

from __future__ import annotations

import argparse
import asyncio
from collections.abc import Iterator
import contextlib
from datetime import datetime, timezone
import json
import os
import sys
from typing import Any

from websockets.asyncio.client import connect
from websockets.asyncio.server import ServerConnection, serve


def _emit(kind: str, **fields: Any) -> None:
    print(json.dumps({"type": kind, **fields}, separators=(",", ":")), flush=True)


def _parse_message(message: str | bytes) -> dict[str, Any] | None:
    try:
        value = json.loads(message)
    except (json.JSONDecodeError, UnicodeDecodeError, TypeError):
        return None
    return value if isinstance(value, dict) else None


def _thread_id_from_result(message: dict[str, Any]) -> str | None:
    result = message.get("result")
    if not isinstance(result, dict):
        return None
    thread = result.get("thread")
    if not isinstance(thread, dict):
        return None
    # The TUI opens an ephemeral thread to generate a conversation title.
    # It is an auxiliary request, not a change of the displayed conversation.
    if thread.get("ephemeral") is True:
        return None
    thread_id = thread.get("id")
    return thread_id if isinstance(thread_id, str) else None


def _turn_id_from_result(message: dict[str, Any]) -> str | None:
    result = message.get("result")
    if not isinstance(result, dict):
        return None
    turn = result.get("turn")
    if not isinstance(turn, dict):
        return None
    turn_id = turn.get("id")
    return turn_id if isinstance(turn_id, str) else None


def _turn_id_from_notification(message: dict[str, Any]) -> str | None:
    params = message.get("params")
    if not isinstance(params, dict):
        return None
    turn = params.get("turn")
    if isinstance(turn, dict) and isinstance(turn.get("id"), str):
        return turn["id"]
    turn_id = params.get("turnId")
    return turn_id if isinstance(turn_id, str) else None


def _thread_id_from_notification(message: dict[str, Any]) -> str | None:
    params = message.get("params")
    if not isinstance(params, dict):
        return None
    thread = params.get("thread")
    if isinstance(thread, dict) and isinstance(thread.get("id"), str):
        return thread["id"]
    thread_id = params.get("threadId")
    return thread_id if isinstance(thread_id, str) else None


def _async_question_answers(item: dict[str, Any]) -> Iterator[tuple[str, int]]:
    opening = "<send_user_message_question_reply>"
    closing = "</send_user_message_question_reply>"
    for content in item.get("content") or []:
        if not isinstance(content, dict) or not isinstance(content.get("text"), str):
            continue
        text = content["text"].strip()
        if not (text.startswith(opening) and text.endswith(closing)):
            continue
        try:
            answers = json.loads(text[len(opening):-len(closing)])
        except ValueError:
            continue
        if not isinstance(answers, list):
            continue
        for answer in answers:
            if not isinstance(answer, dict):
                continue
            with contextlib.suppress(ValueError, TypeError):
                # The TUI encodes the tool name, item ID, and question index.
                tool, item_id, index = json.loads(answer.get("questionItemId"))
                if tool == "request_user_input_async" and isinstance(item_id, str) and type(index) is int:
                    yield item_id, index


async def _run_proxy(endpoint: str, host: str, trace_questions: bool = False) -> None:
    reported_thread: str | None = None
    async_questions: dict[tuple[str, str], tuple[str, set[int]]] = {}

    def trace(method: str, outcome: str, **metadata: Any) -> None:
        if trace_questions:
            print(json.dumps({
                "timestamp": datetime.now(timezone.utc).isoformat(),
                "method": method,
                "outcome": outcome,
                **metadata,
            }), file=sys.stderr, flush=True)

    async def handler(client: ServerConnection) -> None:
        nonlocal reported_thread
        request_context: dict[str, tuple[str, str | None]] = {}
        turn_threads: dict[str, str] = {}
        pending_questions: dict[tuple[str, str | int], str] = {}

        def report(thread_id: str | None) -> None:
            nonlocal reported_thread
            if thread_id and thread_id != reported_thread:
                reported_thread = thread_id
                _emit("thread", thread_id=thread_id)
                trace("thread", "bound")

        def report_question(message: dict[str, Any]) -> str:
            params = message.get("params")
            rpc_id = message.get("id")
            if not isinstance(params, dict) or not isinstance(rpc_id, (str, int)):
                return "invalid-request"
            thread_id = params.get("threadId")
            turn_id = params.get("turnId")
            item_id = params.get("itemId")
            # Asynchronous prompts still ask the user for an answer.
            if not all(isinstance(value, str) for value in (thread_id, turn_id, item_id)):
                return "invalid-ids"
            if reported_thread is None:
                return "thread-unbound"
            if thread_id != reported_thread:
                return "different-thread"
            request_id = f"{turn_id}:{item_id}"
            key = (thread_id, rpc_id)
            if pending_questions.get(key) == request_id:
                return "duplicate"
            pending_questions[key] = request_id
            _emit("question-asked", thread_id=thread_id, request_id=request_id)
            return "forwarded"

        def resolve_question(thread_id: Any, rpc_id: Any) -> bool:
            if isinstance(thread_id, str) and isinstance(rpc_id, (str, int)):
                request_id = pending_questions.pop((thread_id, rpc_id), None)
                if request_id is not None:
                    _emit("question-resolved", thread_id=thread_id, request_id=request_id)
                    return True
            return False

        def handle_completed_item(message: dict[str, Any]) -> None:
            params = message.get("params")
            if not isinstance(params, dict) or not isinstance(params.get("item"), dict):
                return
            thread_id, turn_id, item = params.get("threadId"), params.get("turnId"), params["item"]
            if not isinstance(thread_id, str) or thread_id != reported_thread:
                return
            if item.get("type") == "userMessage":
                for item_id, index in _async_question_answers(item):
                    key = (thread_id, item_id)
                    if key in async_questions:
                        request_id, unanswered = async_questions[key]
                        unanswered.discard(index)
                        if not unanswered:
                            del async_questions[key]
                            _emit("question-resolved", thread_id=thread_id, request_id=request_id)
                            trace("item/completed", "question-resolved")
            elif item.get("type") == "agentMessage" and item.get("delivery") == "async":
                questions, item_id = item.get("questions"), item.get("id")
                if not (isinstance(questions, list) and questions
                        and isinstance(item_id, str) and isinstance(turn_id, str)):
                    return
                key = (thread_id, item_id)
                if key not in async_questions:
                    request_id = f"{turn_id}:{item_id}"
                    async_questions[key] = (request_id, set(range(len(questions))))
                    _emit("question-asked", thread_id=thread_id, request_id=request_id)
                    trace("item/completed", "question-asked")

        try:
            async with connect(endpoint, compression=None, max_size=None) as upstream:

                async def toward_upstream() -> None:
                    async for raw in client:
                        message = _parse_message(raw)
                        if message is not None:
                            request_id = message.get("id")
                            method = message.get("method")
                            if isinstance(request_id, (str, int)) and method in {
                                "thread/start",
                                "thread/resume",
                                "thread/fork",
                                "turn/start",
                            }:
                                params = message.get("params")
                                thread_id = (
                                    params.get("threadId")
                                    if isinstance(params, dict)
                                    else None
                                )
                                request_context[str(request_id)] = (
                                    str(method),
                                    thread_id if isinstance(thread_id, str) else None,
                                )
                        await upstream.send(raw)

                async def toward_client() -> None:
                    async for raw in upstream:
                        message = _parse_message(raw)
                        if message is not None:
                            response_id = message.get("id")
                            method = message.get("method")
                            # Server requests can reuse a client request's ID.
                            # Only a response may consume the client-side entry.
                            context = (
                                request_context.pop(str(response_id), None)
                                if method is None and isinstance(response_id, (str, int))
                                else None
                            )
                            if context is not None:
                                request_method, request_thread_id = context
                                if request_method in {"thread/start", "thread/resume", "thread/fork"}:
                                    # A shared app-server can deliver lifecycle
                                    # notifications for other threads.  Only a
                                    # response to this TUI's own selection request
                                    # identifies the buffer's thread.
                                    report(_thread_id_from_result(message))
                                elif request_method == "turn/start":
                                    turn_id = _turn_id_from_result(message)
                                    thread_id = request_thread_id or reported_thread
                                    if turn_id and thread_id:
                                        turn_threads[turn_id] = thread_id
                                        trace(request_method, "received")
                            if method == "item/tool/requestUserInput":
                                outcome = report_question(message)
                                if trace_questions:
                                    params = message.get("params")
                                    fields = params if isinstance(params, dict) else {}
                                    field_types = {
                                        name: type(fields[name]).__name__
                                        for name in ("threadId", "turnId", "itemId", "isBlocking", "questions")
                                        if name in fields
                                    }
                                    trace(method, outcome, id_type=type(response_id).__name__,
                                          field_types=field_types, is_blocking=fields.get("isBlocking") is True)
                            elif method == "serverRequest/resolved":
                                params = message.get("params")
                                forwarded = isinstance(params, dict) and resolve_question(
                                    params.get("threadId"), params.get("requestId")
                                )
                                trace(method, "forwarded" if forwarded else "untracked")
                            elif method == "item/completed":
                                handle_completed_item(message)
                            elif method == "turn/completed":
                                turn_id = _turn_id_from_notification(message)
                                thread_id = (
                                    turn_threads.pop(turn_id, None)
                                    if turn_id
                                    else None
                                )
                                thread_id = thread_id or _thread_id_from_notification(message)
                                # Report only the displayed durable thread.
                                # This excludes title-generation turns and
                                # unrelated shared-server notifications.
                                if thread_id and thread_id == reported_thread:
                                    _emit(
                                        "attention",
                                        thread_id=thread_id,
                                        turn_id=turn_id,
                                    )
                                    trace(method, "forwarded")
                            elif trace_questions and isinstance(method, str) and (
                                "id" in message or any(
                                    word in method.lower()
                                    for word in ("userinput", "user_input", "question", "elicitation")
                                )
                            ):
                                trace(method, "received")
                        await client.send(raw)

                tasks = {
                    asyncio.create_task(toward_upstream()),
                    asyncio.create_task(toward_client()),
                }
                done, pending = await asyncio.wait(
                    tasks, return_when=asyncio.FIRST_COMPLETED
                )
                for task in pending:
                    task.cancel()
                await asyncio.gather(*done, *pending, return_exceptions=True)
        except Exception as exc:  # noqa: BLE001
            _emit("error", message=str(exc))
            with contextlib.suppress(Exception):
                await client.close(code=1011, reason="upstream connection failed")
        finally:
            for thread_id, rpc_id in tuple(pending_questions):
                resolve_question(thread_id, rpc_id)

    async with serve(handler, host, 0, compression=None, max_size=None) as server:
        socket = server.sockets[0]
        port = socket.getsockname()[1]
        _emit("ready", endpoint=f"ws://{host}:{port}", filters_ephemeral=True)
        trace("proxy", "listening", port=port)
        await asyncio.Future()


async def _thread_is_durable(endpoint: str, thread_id: str) -> bool:
    """Validate bindings from older proxies without restarting their sockets."""
    async with connect(endpoint, compression=None, max_size=None) as websocket:
        async def request(request_id: int, method: str, params: dict) -> dict:
            await websocket.send(json.dumps(dict(id=request_id, method=method, params=params)))
            async for raw in websocket:
                message = _parse_message(raw)
                if message and message.get("id") == request_id:
                    return message
            return {}

        initialized = await request(1, "initialize", {
            "clientInfo": {"name": "codex-attn", "version": "1"},
            "capabilities": {"experimentalApi": True},
        })
        if "result" not in initialized:
            return False
        await websocket.send(json.dumps({"method": "initialized", "params": {}}))
        response = await request(2, "thread/read", {
            "threadId": thread_id, "includeTurns": False,
        })
        return _thread_id_from_result(response) == thread_id


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--endpoint", required=True)
    parser.add_argument("--host", default="127.0.0.1")
    parser.add_argument("--check-thread")
    args = parser.parse_args()
    try:
        if args.check_thread:
            durable = asyncio.run(asyncio.wait_for(
                _thread_is_durable(args.endpoint, args.check_thread), 10
            ))
            return 0 if durable else 1
        trace_questions = os.environ.get("CODEX_ATTN_TRACE_QUESTIONS") == "1"
        asyncio.run(_run_proxy(args.endpoint, args.host, trace_questions))
    except KeyboardInterrupt:
        return 130
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
