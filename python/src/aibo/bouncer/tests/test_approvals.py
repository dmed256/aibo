from unittest import IsolatedAsyncioTestCase
from unittest.mock import AsyncMock, patch

from httpx import ASGITransport, AsyncClient

from aibo.bouncer.codex import CodexAppServer
from aibo.bouncer.main import create_app
from aibo.server.events import EventHub
from aibo.server.routes.system import compact_event

ITEM = {"threadId": "thread", "turnId": "turn", "itemId": "item"}


class ApprovalTests(IsolatedAsyncioTestCase):
    def setUp(self) -> None:
        self.codex = CodexAppServer("unused")
        self.send = self.enterContext(
            patch.object(self.codex, "_send", new_callable=AsyncMock)
        )

    async def test_command_decision_is_restricted_and_sent_once(self) -> None:
        async with self.codex.events() as events:
            self.codex._publish_event(
                {
                    "id": 0,
                    "method": "item/commandExecution/requestApproval",
                    "params": {
                        **ITEM,
                        "command": "pwd",
                        "availableDecisions": ["accept", "acceptForSession", "decline"],
                    },
                }
            )
            snapshot = events.get_nowait()
            self.assertEqual(snapshot, self.codex.approval_snapshot())
            request = snapshot["params"]["approvals"][0]
            self.assertEqual(list(request["choices"]), ["accept", "decline"])
            self.assertIn("pwd", request["details"])
            self.send.assert_not_awaited()
            path = "/approvals/" + request["id"]
            transport = ASGITransport(app=create_app(self.codex))
            async with AsyncClient(
                transport=transport, base_url="http://test"
            ) as client:
                for choice, status in [
                    ("acceptForSession", 422),
                    ("cancel", 409),
                    ("accept", 200),
                    ("decline", 409),
                ]:
                    response = await client.post(path, json={"decision": choice})
                    self.assertEqual(response.status_code, status)
            self.send.assert_awaited_once_with(
                {"id": 0, "result": {"decision": "accept"}}
            )
            self.assertEqual(events.get_nowait()["params"]["approvals"], [])

    async def test_permission_scope(self) -> None:
        permissions = {"network": {"enabled": True}}
        for decision, granted in [("decline", {}), ("accept", permissions)]:
            self.codex._publish_event(
                {
                    "id": "request",
                    "method": "item/permissions/requestApproval",
                    "params": {**ITEM, "permissions": permissions},
                }
            )
            await self.codex.decide(next(iter(self.codex.approvals)), decision)
            self.send.assert_awaited_with(
                {"id": "request", "result": {"permissions": granted, "scope": "turn"}}
            )

    async def test_file_review_expires_on_completion(self) -> None:
        change = {"path": "file", "kind": {"type": "add"}, "diff": "+text"}
        self.codex._publish_event(
            {
                "method": "item/fileChange/patchUpdated",
                "params": {**ITEM, "changes": [change]},
            }
        )
        self.codex._publish_event(
            {"method": "item/fileChange/requestApproval", "id": 7, "params": ITEM}
        )
        request = self.codex.approval_snapshot()["params"]["approvals"][0]
        self.assertIn("+text", request["details"])
        self.codex._publish_event(
            {
                "method": "turn/completed",
                "params": {"threadId": "thread", "turn": {"id": "turn"}},
            }
        )
        with self.assertRaises(ValueError):
            await self.codex.decide(request["id"], "accept")
        self.send.assert_not_awaited()

    async def test_resolved_request_cannot_answer_reused_id(self) -> None:
        request = {"id": 5, "method": "item/fileChange/requestApproval", "params": ITEM}
        self.codex._publish_event(request)
        old = next(iter(self.codex.approvals))
        self.codex._publish_event(
            {
                "method": "serverRequest/resolved",
                "params": {"threadId": "thread", "requestId": 5},
            }
        )
        self.codex._publish_event(request)
        with self.assertRaises(ValueError):
            await self.codex.decide(old, "decline")
        self.send.assert_not_awaited()
        self.assertEqual(len(self.codex.approvals), 1)

    async def test_reconnect_replays_pending_only(self) -> None:
        hub = EventHub()
        event = {"kind": "approvals", "approvals": [{"id": "request"}]}
        hub.publish(event)
        async with hub.subscribe() as events:
            self.assertEqual(compact_event(events.get_nowait()), event)
            hub.publish({"kind": "approvals", "approvals": []})
            self.assertEqual(events.get_nowait()["approvals"], [])
        async with hub.subscribe() as events:
            self.assertTrue(events.empty())
