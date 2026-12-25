from __future__ import annotations

import json
from typing import Any, Literal
from uuid import uuid4

from pydantic import BaseModel


class ApprovalDecision(BaseModel):
    decision: Literal["accept", "decline", "cancel"]


class Approval:
    def __init__(
        self, request: dict[str, Any], changes: list[dict[str, Any]] | None
    ) -> None:
        self.id = uuid4().hex
        self.request_id = request["id"]
        self.params = request["params"]
        self.kind = request["method"].split("/")[1]
        self.changes = changes

    def choices(self) -> dict[str, str]:
        if self.kind == "permissions":
            return {"accept": "Allow for this turn", "decline": "Deny"}
        choices = {"accept": "Allow once", "decline": "Deny", "cancel": "Stop turn"}
        offered = self.params.get("availableDecisions")
        if offered is not None:
            choices = {key: text for key, text in choices.items() if key in offered}
        if self.kind == "fileChange":
            if self.params.get("grantRoot"):
                choices["accept"] = "Allow writes under this root for the session"
            elif not self.changes:
                del choices["accept"]
        elif not (
            self.params.get("command") or self.params.get("networkApprovalContext")
        ):
            choices.pop("accept", None)
        return choices

    def public(self) -> dict[str, Any]:
        titles = {
            "commandExecution": "Command",
            "fileChange": "File changes",
            "permissions": "Extra permissions",
        }
        fields = {
            "reason": "Reason",
            "cwd": "Directory",
            "environmentId": "Environment",
            "kind": "Action",
            "command": "Command",
            "networkApprovalContext": "Network",
            "additionalPermissions": "Extra permissions",
            "permissions": "Permissions",
            "grantRoot": "Session write access",
        }
        lines = []
        for key, label in fields.items():
            value = self.params.get(key)
            if value is not None:
                text = value if isinstance(value, str) else json.dumps(value, indent=2)
                lines.append(f"{label}: {text}")
        if self.changes:
            for change in self.changes:
                path = change["path"]
                if destination := change["kind"].get("move_path"):
                    path = f"{path} -> {destination}"
                lines.append(f"{path} ({change['kind']['type']})\n{change['diff']}")
        return {
            "id": self.id,
            "thread_id": self.params["threadId"],
            "title": titles[self.kind],
            "details": "\n".join(lines),
            "choices": self.choices(),
        }

    def result(self, decision: str) -> dict[str, Any]:
        if decision not in self.choices():
            raise ValueError("Decision not available for this request")
        if self.kind == "permissions":
            permissions = self.params["permissions"] if decision == "accept" else {}
            return {"permissions": permissions, "scope": "turn"}
        return {"decision": decision}

    def resolved_by(self, method: str, params: dict[str, Any]) -> bool:
        if self.params["threadId"] != params.get("threadId"):
            return False
        if method == "serverRequest/resolved":
            return bool(params["requestId"] == self.request_id)
        if method == "turn/completed":
            return bool(params["turn"]["id"] == self.params["turnId"])
        return method == "thread/closed"
