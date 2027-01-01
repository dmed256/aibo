import asyncio
from pathlib import Path
from typing import Any, cast
from uuid import UUID

import sqlalchemy as sa
from fastapi import APIRouter, Depends, HTTPException, Request, status
from sqlalchemy.ext.asyncio import AsyncSession

from aibo.bouncer.client import BouncerClient, BouncerError
from aibo.common.time import now_utc
from aibo.core import workspace
from aibo.core.settings import default_service_tier, get_models
from aibo.core.titles import needs_title
from aibo.db.client import get_db
from aibo.db.models import ChatMessageModel, ChatModel
from aibo.server import history, schemas
from aibo.server.delegation import source_content
from aibo.server.dependencies import get_bouncer
from aibo.server.routes.attachments import validate_paths
from aibo.server.routes.common import not_found, publish
from aibo.server.titles import TitleGenerator

router = APIRouter()


async def set_native_goal(
    bouncer: BouncerClient, thread_id: str, objective: str | None
) -> dict[str, Any] | None:
    try:
        return cast(
            dict[str, Any] | None,
            (await bouncer.set_goal(thread_id, objective))["goal"],
        )
    except BouncerError as error:
        if error.status_code != 404:
            raise
        # Rolling backend upgrades must not interrupt the bouncer's active turns.
        # Keep the requested objective, but never present it as a running goal.
        return {"objective": objective, "status": "unavailable"} if objective else None


async def resume_chat(
    db: AsyncSession, bouncer: BouncerClient, chat: ChatModel
) -> None:
    if chat.codex_thread_id:
        try:
            resumed = await bouncer.resume_thread(chat.codex_thread_id)
            if "goal" in resumed:
                chat.goal = resumed["goal"]
        except BouncerError as error:
            never_started = not await db.scalar(
                sa.select(ChatMessageModel.id)
                .where(
                    ChatMessageModel.chat_id == chat.id,
                    sa.or_(
                        ChatMessageModel.kind == workspace.MessageKind.ASSISTANT,
                        ChatMessageModel.data["event"]
                        .as_string()
                        .in_(["turn_started", "turn/completed"]),
                    ),
                )
                .limit(1)
            )
            if "no rollout found for thread id" not in str(error) or not never_started:
                raise
            chat.codex_thread_id = None
            chat.goal = None


@router.put("/chats/{chat_id}/goal", response_model=schemas.Chat)
async def set_chat_goal(
    chat_id: UUID,
    body: schemas.SetGoal,
    request: Request,
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> schemas.Chat:
    chat = await workspace.get_chat(db, chat_id)
    if not chat:
        raise not_found("chat")
    objective = None
    if body.enabled:
        message = next(
            (
                item
                for item in reversed(chat.messages)
                if item.kind == workspace.MessageKind.USER
                and (not body.message_id or item.id == body.message_id)
                and not item.data.get("streaming")
            ),
            None,
        )
        if body.message_id and not message:
            raise not_found("user message")
        objective = workspace.goal_objective(chat, message) if message else ""
        if not objective.strip():
            raise HTTPException(status_code=422, detail="Select a message with text")
    try:
        await resume_chat(db, bouncer, chat)
        if chat.codex_thread_id:
            chat.goal = await set_native_goal(bouncer, chat.codex_thread_id, objective)
        else:
            chat.goal = (
                {"objective": objective, "status": "pending"} if body.enabled else None
            )
    except BouncerError as error:
        raise HTTPException(status_code=502, detail=str(error)) from error
    chat.goal_enabled = bool(chat.goal and chat.goal["status"] in ("active", "pending"))
    await db.commit()
    response = schemas.Chat.from_model(chat)
    publish(request, {"kind": "chat_updated", "chat": response.model_dump(mode="json")})
    return response


@router.post("/chats/{chat_id}/submit", response_model=schemas.StartedTurn)
async def submit_message(
    chat_id: UUID,
    body: schemas.SubmitMessage,
    request: Request,
    compact: bool = False,
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> schemas.StartedTurn:
    if not body.request_id:
        return await _submit_message(chat_id, body, request, compact, db, bouncer)
    # Claim a request in a short transaction. Never hold this lock over a model call.
    await db.scalar(
        sa.select(ChatModel.id).where(ChatModel.id == chat_id).with_for_update()
    )
    chat = await workspace.get_chat(db, chat_id, include_messages=False)
    if not chat:
        raise not_found("chat")
    message = await db.scalar(
        sa.select(ChatMessageModel).where(
            ChatMessageModel.chat_id == chat_id,
            ChatMessageModel.external_id == "submit:" + body.request_id,
        )
    )
    if message:
        state = message.data.get("submission_state")
        if state == "sent":
            if compact:
                snapshot = await history.history(db, chat_id)
            else:
                full = await workspace.get_chat(db, chat_id)
                assert full is not None
                snapshot = schemas.Chat.from_model(full)
            return schemas.StartedTurn(
                chat=snapshot,
                turn_id=message.data["submission_turn_id"],
            )
        if state == "sending":
            raise HTTPException(
                409, "This message is already sending. Check the chat before retrying."
            )
    else:
        message = await workspace.append_message(
            db,
            chat,
            kind=workspace.MessageKind.USER,
            content=body.text,
            external_id="submit:" + body.request_id,
            data={
                "attachments": body.attachments,
                "user_message": body.text,
                "submission_id": body.request_id,
                "submission_combo": body.combo.model_dump() if body.combo else None,
            },
        )
    message.data = {
        **message.data,
        "submission_state": "sending",
        "submission_error": None,
    }
    chat.updated_at = now_utc()
    await db.commit()
    publish(
        request,
        {
            "kind": "chat_updated",
            "chat": schemas.ChatSummary.from_model(chat).model_dump(mode="json"),
        },
    )
    try:
        result = await _submit_message(
            chat_id,
            schemas.SubmitMessage(
                message_id=message.id, combo=message.data.get("submission_combo")
            ),
            request,
            compact,
            db,
            bouncer,
        )
    except (Exception, asyncio.CancelledError) as error:
        # Even validation failures belong to the message, not the shared composer.
        await db.rollback()
        message = await db.scalar(
            sa.select(ChatMessageModel).where(
                ChatMessageModel.chat_id == chat_id,
                ChatMessageModel.external_id == "submit:" + body.request_id,
            )
        )
        if message and message.data.get("submission_state") != "sent":
            detail = (
                str(error.detail)
                if isinstance(error, HTTPException)
                else "Delivery could not be confirmed. Check the chat before resending."
            )
            if isinstance(error, HTTPException) and error.status_code >= 500:
                detail += (
                    " Delivery could not be confirmed; check the chat before resending."
                )
            message.data = {
                **message.data,
                "submission_state": "failed",
                "submission_error": detail,
            }
            chat = await workspace.get_chat(db, chat_id, include_messages=False)
            if chat:
                chat.updated_at = now_utc()
            await db.commit()
            if chat:
                publish(
                    request,
                    {
                        "kind": "chat_updated",
                        "chat": schemas.ChatSummary.from_model(chat).model_dump(
                            mode="json"
                        ),
                    },
                )
        raise
    return result


async def _submit_message(
    chat_id: UUID,
    body: schemas.SubmitMessage,
    request: Request,
    compact: bool = False,
    db: AsyncSession = Depends(get_db),
    bouncer: BouncerClient = Depends(get_bouncer),
) -> schemas.StartedTurn:
    chat = await workspace.get_chat(db, chat_id, include_messages=not compact)
    if not chat:
        raise not_found("chat")
    message = (
        await db.scalar(
            sa.select(ChatMessageModel).where(
                ChatMessageModel.id == body.message_id,
                ChatMessageModel.chat_id == chat.id,
                ChatMessageModel.kind == workspace.MessageKind.USER,
            )
        )
        if body.message_id
        else None
    )
    if body.message_id and not message:
        raise not_found("user message")
    if (
        body.m_context is not None or body.source_message_id
    ) and chat.kind != workspace.ChatKind.BOT:
        raise HTTPException(
            status_code=422, detail="delegation is only valid for bot chats"
        )
    text = message.content if message else body.text
    attachments = message.data.get("attachments", []) if message else body.attachments
    if body.source_message_id:
        text, attachments = await source_content(db, body.source_message_id)
    user_message = text
    if not isinstance(attachments, list) or not all(
        isinstance(path, str) for path in attachments
    ):
        raise HTTPException(
            status_code=422, detail="message attachments must be a list of paths"
        )
    if body.m_context is not None:
        text = workspace.delegation_message(text, body.m_context)
    cwd = (
        str(Path.home())
        if chat.kind == workspace.ChatKind.MANAGER
        else (chat.location.path if chat.location else None)
    )
    if not cwd or not Path(cwd).is_dir():
        notice = (
            "Blocked: the selected working directory does not exist."
            if chat.location
            else "Blocked: select a working directory before sending."
        )
        if (
            chat.status != workspace.ChatStatus.BLOCKED
            or (await workspace.query_chat_notice(db, chat))[0] != notice
        ):
            await workspace.set_status(db, chat, workspace.ChatStatus.BLOCKED)
            await workspace.append_message(
                db,
                chat,
                kind=workspace.MessageKind.EVENT,
                content=notice,
                data={"event": "location_unavailable"},
            )
            await workspace.create_notification(db, chat=chat, body=notice)
            await db.commit()
            publish(
                request,
                {
                    "kind": "chat_updated",
                    "chat": (
                        await history.history(db, chat_id)
                        if compact
                        else schemas.Chat.from_model(chat)
                    ).model_dump(mode="json"),
                },
            )
        raise HTTPException(
            status_code=status.HTTP_422_UNPROCESSABLE_ENTITY,
            detail=notice,
        )
    validate_paths(attachments)

    context = await workspace.refresh_context(db, chat)
    if attachments:
        labels = ", ".join(
            f"img{i} = Image #{i}" for i in range(1, len(attachments) + 1)
        )
        context += f"\n\nImages attached to this message, in order: {labels}."
    model: str | None
    effort: str | None
    if body.combo:
        model, effort = body.combo.model, body.combo.effort
        service_tier = body.combo.service_tier or default_service_tier(model)
        chat.model_override = model
        chat.model_reasoning_effort = effort
        chat.model_service_tier = service_tier
    elif chat.model_override:
        model = chat.model_override
        effort = chat.model_reasoning_effort
        service_tier = chat.model_service_tier
    else:
        models = await get_models(db)
        if chat.kind == workspace.ChatKind.MANAGER:
            model, effort = models.manager_model, models.manager_model_reasoning_effort
        else:
            model, effort = models.bot_model, models.bot_model_reasoning_effort
        service_tier = None
    if not message:
        message = await workspace.append_message(
            db,
            chat,
            kind=workspace.MessageKind.USER,
            content=text,
            data={
                "attachments": attachments,
                "user_message": user_message,
                **(
                    {"source_message_id": str(body.source_message_id)}
                    if body.source_message_id
                    else {}
                ),
            },
        )
    await workspace.set_status(db, chat, workspace.ChatStatus.QUEUED)
    await db.commit()

    try:
        await resume_chat(db, bouncer, chat)
        if not chat.codex_thread_id:
            instructions = await db.scalar(
                sa.select(ChatMessageModel.content)
                .where(
                    ChatMessageModel.chat_id == chat.id,
                    ChatMessageModel.kind == workspace.MessageKind.SYSTEM,
                )
                .order_by(ChatMessageModel.created_at, ChatMessageModel.id)
                .limit(1)
            )
            response = await bouncer.start_thread(
                cwd=cwd,
                instructions=instructions or "",
                model=model,
                service_tier=service_tier,
            )
            chat.codex_thread_id = response["thread"]["id"]
            await db.commit()
        thread_id = chat.codex_thread_id
        if not thread_id:
            raise KeyError("thread.id")
        # Only a goal manually set before the thread existed needs activation.
        if chat.goal and chat.goal["status"] == "pending":
            chat.goal = await set_native_goal(
                bouncer, thread_id, chat.goal["objective"]
            )
        chat.goal_enabled = bool(chat.goal and chat.goal["status"] == "active")
        if db.is_modified(chat):
            await db.commit()
        response = await bouncer.start_turn(
            thread_id=thread_id,
            text=text,
            attachments=attachments,
            cwd=cwd,
            context=context,
            model=model,
            model_reasoning_effort=effort,
            service_tier=service_tier,
        )
        turn_id = str(response["turn"]["id"])
        if message.data.get("submission_id"):
            message.data = {
                **message.data,
                "submission_state": "sent",
                "submission_turn_id": turn_id,
            }
        chat.active_turn_id = turn_id
        await workspace.set_status(db, chat, workspace.ChatStatus.RUNNING)
        await workspace.append_message(
            db,
            chat,
            kind=workspace.MessageKind.EVENT,
            content="Codex turn started",
            data={"event": "turn_started", "turn_id": chat.active_turn_id},
        )
        await db.commit()
    except (BouncerError, KeyError) as error:
        await workspace.set_status(db, chat, workspace.ChatStatus.ERROR)
        notice = f"The turn could not continue: {str(error).rstrip('.')}."
        await workspace.append_message(
            db,
            chat,
            kind=workspace.MessageKind.ERROR,
            content=notice,
            data={"event": "turn_start_failed"},
        )
        await workspace.create_notification(db, chat=chat, body=notice)
        await db.commit()
        publish(
            request,
            {
                "kind": "chat_updated",
                "chat": (
                    await history.history(db, chat_id)
                    if compact
                    else schemas.Chat.from_model(chat)
                ).model_dump(mode="json"),
            },
        )
        raise HTTPException(
            status_code=status.HTTP_502_BAD_GATEWAY, detail=str(error)
        ) from error
    result = schemas.StartedTurn(
        chat=(
            await history.history(db, chat_id)
            if compact
            else schemas.Chat.from_model(chat)
        ),
        turn_id=turn_id,
    )
    publish(
        request,
        {
            "kind": "chat_updated",
            "chat": schemas.ChatSummary(**result.chat.model_dump()).model_dump(
                mode="json"
            ),
        },
    )
    titles: TitleGenerator | None = getattr(request.app.state, "titles", None)
    if titles and needs_title(chat.title):
        first_user = await db.scalar(
            sa.select(ChatMessageModel)
            .where(
                ChatMessageModel.chat_id == chat.id,
                ChatMessageModel.kind == workspace.MessageKind.USER,
            )
            .order_by(ChatMessageModel.created_at, ChatMessageModel.id)
            .limit(1)
        )
        if first_user:
            original = first_user.data.get("user_message")
            titles.schedule(
                chat.id, original if isinstance(original, str) else first_user.content
            )
    return result
