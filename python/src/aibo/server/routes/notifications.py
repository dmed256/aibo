from typing import Literal
from uuid import UUID

import sqlalchemy as sa
from fastapi import APIRouter, Depends, HTTPException, Request, status
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.orm import raiseload, selectinload

from aibo.bouncer.client import BouncerClient, BouncerError
from aibo.common.time import now_utc
from aibo.core import workspace
from aibo.core.settings import default_models, get_models
from aibo.db.client import get_db
from aibo.db.models import ChatModel, NotificationModel
from aibo.server import schemas
from aibo.server.account_usage import account_usage
from aibo.server.dependencies import get_bouncer
from aibo.server.routes.common import not_found, publish

router = APIRouter()


@router.post(
    "/notifications",
    response_model=schemas.Notification,
    status_code=status.HTTP_201_CREATED,
)
async def create_notification(
    body: schemas.CreateNotification,
    request: Request,
    db: AsyncSession = Depends(get_db),
) -> schemas.Notification:
    chat = await workspace.get_chat(
        db, body.chat_id, include_shadow=True, include_messages=False
    )
    if not chat:
        raise not_found("chat")
    try:
        notification = await workspace.create_notification(
            db, chat=chat, body=body.body
        )
    except ValueError as error:
        raise HTTPException(
            status_code=status.HTTP_422_UNPROCESSABLE_ENTITY, detail=str(error)
        ) from error
    await db.commit()
    response = schemas.Notification.from_model(notification)
    publish(
        request,
        {
            "kind": "notification_created",
            "notification": response.model_dump(mode="json"),
        },
    )
    return response


@router.get("/notifications", response_model=schemas.Sidebar)
async def get_sidebar(
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> schemas.Sidebar:
    sidebar = await list_notifications(db)
    sidebar.default_models = default_models(await get_models(db))
    try:
        sidebar.account_usage = account_usage(await bouncer.rate_limits())
    except BouncerError:
        # Account telemetry must not prevent reading notifications.
        pass
    return sidebar


async def list_notifications(db: AsyncSession = Depends(get_db)) -> schemas.Sidebar:
    active = list(
        (
            await db.scalars(
                sa.select(ChatModel)
                .options(*workspace.summary_options(db))
                .where(
                    ChatModel.kind != workspace.ChatKind.SHADOW,
                    ChatModel.status.in_(
                        [workspace.ChatStatus.QUEUED, workspace.ChatStatus.RUNNING]
                    ),
                )
                .order_by(*workspace.chat_order(db), ChatModel.id.desc())
            )
        ).all()
    )
    base = (
        sa.select(NotificationModel)
        .join(NotificationModel.chat)
        .options(
            selectinload(NotificationModel.chat).options(*workspace.summary_options(db))
        )
        .where(ChatModel.kind != workspace.ChatKind.SHADOW)
        .order_by(
            NotificationModel.created_at.desc(),
            NotificationModel.id.desc(),
        )
    )
    unread = list(
        (await db.scalars(base.where(NotificationModel.read_at.is_(None)))).all()
    )
    read = list(
        (
            await db.scalars(
                base.where(NotificationModel.read_at.is_not(None)).limit(
                    max(0, 50 - len(active) - len(unread))
                )
            )
        ).all()
    )
    read_count = await db.scalar(
        sa.select(sa.func.count())
        .select_from(NotificationModel)
        .join(NotificationModel.chat)
        .where(
            ChatModel.kind != workspace.ChatKind.SHADOW,
            NotificationModel.read_at.is_not(None),
        )
    )
    pinned = await pinned_chats(db)
    return schemas.Sidebar(
        pinned=[schemas.ChatRow.from_model(chat) for chat in pinned],
        active=[schemas.ChatSummary.from_model(chat) for chat in active],
        unread=[schemas.Notification.from_model(item) for item in unread],
        read=[schemas.Notification.from_model(item) for item in read],
        read_count=read_count or 0,
    )


async def pinned_chats(db: AsyncSession, *, lock: bool = False) -> list[ChatModel]:
    # Lock in stable UUID order, then sort the values read after any lock wait.
    query = (
        sa.select(ChatModel)
        .options(raiseload(ChatModel.messages))
        .where(
            ChatModel.kind != workspace.ChatKind.SHADOW,
            ChatModel.pinned_at.is_not(None),
            ChatModel.archived_at.is_(None),
        )
        .order_by(ChatModel.id)
    )
    rows = await db.scalars(query.with_for_update() if lock else query)
    # Existing and newly appended pins without a position keep pin-time order.
    return sorted(
        rows, key=lambda c: (c.pin_position is None, c.pin_position, c.pinned_at)
    )


@router.post("/chats/{chat_id}/pin/{direction}")
async def move_pin(
    chat_id: UUID,
    direction: Literal["up", "down"],
    request: Request,
    db: AsyncSession = Depends(get_db),
) -> list[schemas.ChatRow]:
    pins = await pinned_chats(db, lock=True)
    index = next((i for i, chat in enumerate(pins) if chat.id == chat_id), None)
    if index is None:
        raise not_found("pinned chat")
    neighbor = index + (-1 if direction == "up" else 1)
    if not 0 <= neighbor < len(pins):
        return [schemas.ChatRow.from_model(chat) for chat in pins]
    pins[index], pins[neighbor] = pins[neighbor], pins[index]
    for position, chat in enumerate(pins):
        chat.pin_position = position
    rows = [schemas.ChatRow.from_model(chat) for chat in pins]
    await db.commit()
    publish(
        request,
        {"kind": "pins_reordered", "pinned": [r.model_dump(mode="json") for r in rows]},
    )
    return rows


@router.post("/chats/{chat_id}/notifications/read")
async def read_chat_notifications(
    chat_id: UUID,
    request: Request,
    db: AsyncSession = Depends(get_db),
) -> dict[str, int]:
    if not await db.scalar(
        sa.select(ChatModel.id).where(
            ChatModel.id == chat_id, ChatModel.kind != workspace.ChatKind.SHADOW
        )
    ):
        raise not_found("chat")
    ids = (
        await db.scalars(
            sa.update(NotificationModel)
            .where(
                NotificationModel.chat_id == chat_id,
                NotificationModel.read_at.is_(None),
            )
            .values(read_at=now_utc())
            .returning(NotificationModel.id)
        )
    ).all()
    await db.commit()
    if ids:
        publish(request, {"kind": "notifications_read", "chat_id": str(chat_id)})
    return {"read": len(ids)}


@router.post(
    "/notifications/{notification_id}/read", response_model=schemas.Notification
)
async def read_notification(
    notification_id: UUID,
    request: Request,
    db: AsyncSession = Depends(get_db),
) -> schemas.Notification:
    notification = await db.scalar(
        sa.select(NotificationModel)
        .join(NotificationModel.chat)
        .options(
            selectinload(NotificationModel.chat).options(*workspace.summary_options(db))
        )
        .where(
            NotificationModel.id == notification_id,
            ChatModel.kind != workspace.ChatKind.SHADOW,
        )
    )
    if not notification:
        raise not_found("notification")
    notification.read_at = notification.read_at or now_utc()
    await db.commit()
    response = schemas.Notification.from_model(notification)
    publish(
        request,
        {
            "kind": "notification_read",
            "notification": response.model_dump(mode="json"),
        },
    )
    return response
