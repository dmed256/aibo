from typing import Any
from uuid import UUID

import sqlalchemy as sa
from fastapi import APIRouter, Depends, HTTPException, Request, WebSocket, status
from sqlalchemy.ext.asyncio import AsyncSession
from starlette.websockets import WebSocketDisconnect

from aibo.bouncer.approvals import ApprovalDecision
from aibo.bouncer.client import BouncerClient, BouncerError
from aibo.common.time import now_utc
from aibo.common.websocket import forward_events
from aibo.db.client import get_db
from aibo.db.models import ChatMessageModel, ChatModel
from aibo.server.dependencies import get_bouncer
from aibo.server.events import EventHub

router = APIRouter()


def compact_event(event: dict[str, Any]) -> dict[str, Any]:
    """Emacs reconciles persisted state; never send unused protocol bodies."""
    result = {
        key: value for key, value in event.items() if key not in {"params", "message"}
    }
    if isinstance(result.get("chat"), dict):
        result["chat"] = {
            key: value for key, value in result["chat"].items() if key != "messages"
        }
    return result


@router.websocket("/events")
async def events(websocket: WebSocket) -> None:
    await websocket.accept()
    hub: EventHub = websocket.app.state.event_hub
    try:
        async with hub.subscribe() as queue:
            await forward_events(
                websocket,
                queue,
                compact_event
                if websocket.query_params.get("compact") == "true"
                else None,
            )
    except WebSocketDisconnect:
        return


@router.post("/approvals/{approval_id}")
async def decide_approval(
    approval_id: str,
    body: ApprovalDecision,
    request: Request,
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> dict[str, str]:
    # The bouncer may publish the removal before returning its HTTP response.
    hub: EventHub = request.app.state.event_hub
    chat_id = next(
        (item.get("chat_id") for item in hub.approvals if item["id"] == approval_id),
        None,
    )
    try:
        await bouncer.decide_approval(approval_id, body.decision)
    except BouncerError as error:
        raise HTTPException(
            status_code=409 if error.status_code == 409 else 502, detail=str(error)
        ) from error
    if chat_id:
        message = await db.scalar(
            sa.select(ChatMessageModel).where(
                ChatMessageModel.chat_id == UUID(chat_id),
                ChatMessageModel.external_id == "approval:" + approval_id,
            )
        )
        if message:
            message.data = {**message.data, "decision": body.decision}
            await db.execute(
                sa.update(ChatModel)
                .where(ChatModel.id == message.chat_id)
                .values(updated_at=now_utc())
            )
            await db.commit()
            hub.publish({"kind": "workspace_changed"})
    return {"status": "ok"}


@router.get("/health")
async def health(
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> dict[str, str]:
    await db.execute(sa.text("SELECT 1"))
    if not await bouncer.health():
        raise HTTPException(
            status_code=status.HTTP_503_SERVICE_UNAVAILABLE,
            detail="bouncer unavailable",
        )
    return {"status": "ok"}
