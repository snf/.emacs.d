import asyncio
import importlib.util
import json
import os
from pathlib import Path
import sys
import unittest

from websockets.asyncio.client import connect
from websockets.asyncio.server import ServerConnection, serve


SCRIPT = Path(__file__).resolve().parents[1] / "codex-app-server-proxy.py"
spec = importlib.util.spec_from_file_location("codex_proxy", SCRIPT)
proxy = importlib.util.module_from_spec(spec)
spec.loader.exec_module(proxy)


class CodexAppServerProxyTests(unittest.IsolatedAsyncioTestCase):
    async def test_reports_blocking_and_async_questions_for_the_displayed_thread(self):
        def question(thread_id, rpc_id, item_id, is_blocking=True):
            return {
                "id": rpc_id,
                "method": "item/tool/requestUserInput",
                "params": {
                    "threadId": thread_id,
                    "turnId": "turn-1",
                    "itemId": item_id,
                    "isBlocking": is_blocking,
                    "questions": [],
                },
            }

        def resolution(thread_id, rpc_id):
            return {"method": "serverRequest/resolved",
                    "params": {"threadId": thread_id, "requestId": rpc_id}}

        # This server-to-client request and the TUI's turn/start use the same ID.
        blocking = question("current-thread", 2, "item-1")
        asynchronous = question("current-thread", 4, "item-2", is_blocking=False)
        asynchronous["params"]["questions"] = [{"question": "Do not log this question"}]

        def completed_item(thread_id, turn_id, item):
            return {"method": "item/completed", "params": {"threadId": thread_id, "turnId": turn_id, "item": item}}

        prompt = {"type": "agentMessage", "id": "call-1", "delivery": "async",
                  "questions": [{"title": "Do not log this question", "options": ["Blue", "Green"]}]}
        prompt_event = completed_item("current-thread", "turn-1", prompt)
        prompt_started = {**prompt_event, "method": "item/started"}
        reply = [{"questionItemId": json.dumps(["request_user_input_async", "call-1", 0]),
                  "question": "Do not log this question", "answer": "Do not log this answer"}]
        reply_event = completed_item("current-thread", "turn-2", {
            "type": "userMessage",
            "content": [{"type": "text", "text": (
                f"<send_user_message_question_reply>\n{json.dumps(reply)}\n</send_user_message_question_reply>"
            )}],
        })
        opened = [
            question("elsewhere", 3, "item-3"), asynchronous, blocking, blocking,
            completed_item("elsewhere", "turn-1", prompt),
            completed_item("current-thread", "turn-1", {**prompt, "questions": None}),
            prompt_started, prompt_event, prompt_event,
        ]
        closed = [
            resolution("elsewhere", 2),
            resolution("current-thread", 2),
            resolution("current-thread", 4),
            {"method": "turn/completed", "params": {"turn": {"id": "turn-1", "status": "completed"}}},
            reply_event,
        ]
        answers = [{"id": request["id"], "result": {"answers": {}}}
                   for request in (blocking, asynchronous)]

        async def upstream_handler(websocket):
            resume = json.loads(await websocket.recv())
            await websocket.send(json.dumps({"id": resume["id"], "result": {"thread": {"id": "current-thread"}}}))
            turn = json.loads(await websocket.recv())
            for frame in opened:
                await websocket.send(json.dumps(frame))
            await websocket.send(json.dumps({"id": turn["id"], "result": {"turn": {"id": "turn-1"}}}))
            for answer in answers:
                self.assertEqual(json.loads(await websocket.recv()), answer)
            for frame in closed:
                await websocket.send(json.dumps(frame))

        async with serve(upstream_handler, "127.0.0.1", 0) as upstream:
            port = upstream.sockets[0].getsockname()[1]
            process = await asyncio.create_subprocess_exec(
                sys.executable, str(SCRIPT), "--endpoint", f"ws://127.0.0.1:{port}",
                stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
                env={**os.environ, "CODEX_ATTN_TRACE_QUESTIONS": "1"},
            )
            try:
                async with asyncio.timeout(5):
                    ready = json.loads(await process.stdout.readline())
                    async with connect(ready["endpoint"]) as client:
                        await client.send(json.dumps({"id": 1, "method": "thread/resume",
                                                      "params": {"threadId": "current-thread"}}))
                        await client.recv()
                        self.assertEqual(json.loads(await process.stdout.readline()),
                                         {"type": "thread", "thread_id": "current-thread"})
                        await client.send(json.dumps({"id": 2, "method": "turn/start",
                                                      "params": {"threadId": "current-thread"}}))
                        for frame in opened:
                            self.assertEqual(json.loads(await client.recv()), frame)
                        await client.recv()  # turn/start response
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-asked", "thread_id": "current-thread", "request_id": "turn-1:item-2",
                        })
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-asked", "thread_id": "current-thread", "request_id": "turn-1:item-1",
                        })
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-asked", "thread_id": "current-thread", "request_id": "turn-1:call-1",
                        })
                        for answer in answers:
                            await client.send(json.dumps(answer))
                        for frame in closed:
                            self.assertEqual(json.loads(await client.recv()), frame)
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-resolved", "thread_id": "current-thread", "request_id": "turn-1:item-1",
                        })
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-resolved", "thread_id": "current-thread", "request_id": "turn-1:item-2",
                        })
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "attention", "thread_id": "current-thread", "turn_id": "turn-1",
                        })
                        self.assertEqual(json.loads(await process.stdout.readline()), {
                            "type": "question-resolved", "thread_id": "current-thread", "request_id": "turn-1:call-1",
                        })
                        trace = [await process.stderr.readline() for _ in range(13)]
                        self.assertNotIn(b"Do not log this question", b"".join(trace))
                        self.assertNotIn(b"Do not log this answer", b"".join(trace))
                        events = [json.loads(line) for line in trace]
                        questions = [event for event in events if event["method"] == "item/tool/requestUserInput"]
                        self.assertEqual([event["outcome"] for event in questions],
                                         ["different-thread", "forwarded", "forwarded", "duplicate"])
                        self.assertIs(questions[1]["is_blocking"], False)
                        self.assertEqual(questions[1]["field_types"]["questions"], "list")
            finally:
                if process.returncode is None:
                    process.terminate()
                    await asyncio.wait_for(process.wait(), 2)

    async def test_relays_overlapping_clients_and_reports_threads(self):
        async def upstream_handler(websocket: ServerConnection) -> None:
            async for raw in websocket:
                message = json.loads(raw)
                thread_id = message["params"]["threadId"]
                if message["method"] in {"thread/start", "thread/resume", "thread/fork"}:
                    await websocket.send(
                        json.dumps(
                            {
                                "method": "thread/started",
                                "params": {"thread": {"id": "unrelated-thread"}},
                            }
                        )
                    )
                    await websocket.send(
                        json.dumps(
                            {
                                "id": message["id"],
                                "result": {"thread": {
                                    "id": thread_id,
                                    "ephemeral": message["params"].get("ephemeral", False),
                                }},
                            }
                        )
                    )
                elif message["method"] == "turn/start":
                    turn_id = f"turn-{message['id']}"
                    await websocket.send(
                        json.dumps(
                            {
                                "id": message["id"],
                                "result": {"turn": {"id": turn_id}},
                            }
                        )
                    )
                    await websocket.send(
                        json.dumps(
                            {
                                "method": "turn/completed",
                                "params": {"turn": {"id": turn_id, "status": "completed"}},
                            }
                        )
                    )

        async with serve(upstream_handler, "127.0.0.1", 0) as upstream:
            upstream_port = upstream.sockets[0].getsockname()[1]
            process = await asyncio.create_subprocess_exec(
                sys.executable,
                str(SCRIPT),
                "--endpoint",
                f"ws://127.0.0.1:{upstream_port}",
                stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
            )
            assert process.stdout is not None
            ready = json.loads(await process.stdout.readline())
            self.assertEqual(ready["type"], "ready")

            try:

                async def round_trip(client, request_id, method, thread_id):
                    request = {
                        "id": request_id,
                        "method": method,
                        "params": {"threadId": thread_id},
                    }
                    await client.send(json.dumps(request))
                    notification = json.loads(await client.recv())
                    self.assertEqual(notification["method"], "thread/started")
                    response = json.loads(await client.recv())
                    self.assertEqual(response["result"]["thread"]["id"], thread_id)
                    event = json.loads(await process.stdout.readline())
                    self.assertEqual(event, {"type": "thread", "thread_id": thread_id})

                    # The title generator uses another connection to this
                    # same proxy.  Its ephemeral thread must not steal the
                    # buffer binding or emit attention on completion.
                    async with connect(ready["endpoint"]) as title_client:
                        await title_client.send(json.dumps({
                            "id": "title-start", "method": "thread/start",
                            "params": {"threadId": "title-thread", "ephemeral": True},
                        }))
                        await title_client.recv()  # lifecycle notification
                        await title_client.recv()  # response
                        await title_client.send(json.dumps({
                            "id": "title-turn", "method": "turn/start",
                            "params": {"threadId": "title-thread"},
                        }))
                        await title_client.recv()
                        await title_client.recv()

                    await client.send(
                        json.dumps(
                            {
                            "id": f"turn-{request_id}",
                            "method": "turn/start",
                            "params": {"threadId": thread_id},
                            }
                        )
                    )
                    turn_response = json.loads(await client.recv())
                    self.assertEqual(turn_response["result"]["turn"]["id"], f"turn-turn-{request_id}")
                    completed = json.loads(await client.recv())
                    self.assertEqual(completed["method"], "turn/completed")
                    attention = json.loads(await asyncio.wait_for(process.stdout.readline(), 2))
                    self.assertEqual(
                        attention,
                        {
                            "type": "attention",
                            "thread_id": thread_id,
                            "turn_id": f"turn-turn-{request_id}",
                        },
                    )

                async with connect(ready["endpoint"]) as active_tui:
                    await round_trip(
                        active_tui,
                        "request-1",
                        "thread/start",
                        "started-thread",
                    )
                    async with connect(ready["endpoint"]) as session_picker:
                        await round_trip(
                            session_picker,
                            "request-2",
                            "thread/resume",
                            "resumed-thread",
                        )
                    await round_trip(active_tui, "request-3", "thread/fork", "forked-thread")

                self.assertIsNone(process.returncode)
            finally:
                process.terminate()
                await asyncio.wait_for(process.wait(), 2)

    async def test_live_binding_check_reads_only_and_rejects_ephemeral_threads(self):
        requests = []

        async def handler(websocket):
            async for raw in websocket:
                message = json.loads(raw)
                requests.append(message["method"])
                if message["method"] == "initialized":
                    continue
                result = {}
                if message["method"] == "thread/read":
                    self.assertFalse(message["params"]["includeTurns"])
                    thread_id = message["params"]["threadId"]
                    if thread_id == "unloaded-title":
                        await websocket.send(json.dumps({"id": message["id"], "error": {"code": -32600}}))
                        continue
                    result = {"thread": {"id": thread_id, "ephemeral": thread_id == "title"}}
                await websocket.send(json.dumps({"id": message["id"], "result": result}))

        async with serve(handler, "127.0.0.1", 0) as server:
            endpoint = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}"
            self.assertTrue(await proxy._thread_is_durable(endpoint, "main"))
            self.assertFalse(await proxy._thread_is_durable(endpoint, "title"))
            self.assertFalse(await proxy._thread_is_durable(endpoint, "unloaded-title"))
        self.assertEqual(requests, ["initialize", "initialized", "thread/read"] * 3)


if __name__ == "__main__":
    unittest.main()
