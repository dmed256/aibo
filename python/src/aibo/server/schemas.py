import datetime as dt
from pathlib import Path
from uuid import UUID

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    computed_field,
    field_validator,
    model_validator,
)

from aibo.common.images import message_image_paths, without_image_result
from aibo.core.workspace import (
    ChatKind,
    ChatStatus,
    MessageKind,
    chat_label,
    chat_notice,
    last_active_at,
)
from aibo.db.models import ChatModel, NotificationModel


class Location(BaseModel):
    model_config = ConfigDict(from_attributes=True)

    id: UUID
    name: str
    path: str


class Project(BaseModel):
    model_config = ConfigDict(from_attributes=True)

    id: UUID
    name: str
    description: str
    archived_at: dt.datetime | None


class Attachment(BaseModel):
    path: Path
    name: str
    size: int
    url: str


class Message(BaseModel):
    model_config = ConfigDict(from_attributes=True)

    id: UUID
    kind: MessageKind
    content: str
    data: dict[str, object]
    created_at: dt.datetime

    _strip_saved_image = field_validator("data")(without_image_result)

    @computed_field
    def attachments(self) -> list[Attachment]:
        paths = message_image_paths(self.data)
        result = []
        for index, raw in enumerate(paths):
            if not isinstance(raw, str):
                continue
            path = Path(raw)
            try:
                size = path.stat().st_size
            except OSError:
                size = 0
            result.append(
                Attachment(
                    path=path,
                    name=path.name,
                    size=size,
                    url=f"/api/messages/{self.id}/attachments/{index}",
                )
            )
        return result


class ChatRow(BaseModel):
    id: UUID
    kind: ChatKind
    label: str
    title: str
    status: ChatStatus
    active: bool
    pending_approval_ids: list[str] = Field(default_factory=list)
    location: Location | None
    project: Project | None

    @classmethod
    def from_model(cls, chat: ChatModel) -> "ChatRow":
        status = ChatStatus(chat.status)
        return cls(
            id=chat.id,
            kind=ChatKind(chat.kind),
            label=chat_label(chat),
            title=chat.title,
            status=status,
            active=status.active,
            pending_approval_ids=chat.pending_approval_ids or [],
            location=(
                Location.model_validate(chat.location)
                if chat.location and chat.kind != ChatKind.MANAGER
                else None
            ),
            project=Project.model_validate(chat.project) if chat.project else None,
        )


class ChatSummary(ChatRow):
    model_config = ConfigDict(protected_namespaces=())
    bot_number: int | None
    manager_number: int | None
    codex_thread_id: str | None
    model_override: str | None
    model_reasoning_effort: str | None
    model_service_tier: str | None
    active_turn_id: str | None
    goal_enabled: bool
    goal: dict[str, object] | None
    tokens_used: int
    token_usage: dict[str, int] | None
    elapsed_seconds: float
    running_since: dt.datetime | None
    activity_at: dt.datetime
    last_active_at: dt.datetime | None
    created_at: dt.datetime

    @classmethod
    def from_model(cls, chat: ChatModel) -> "ChatSummary":
        return cls(
            **dict(ChatRow.from_model(chat)),
            bot_number=chat.bot_number,
            manager_number=chat.manager_number,
            codex_thread_id=chat.codex_thread_id,
            model_override=chat.model_override,
            model_reasoning_effort=chat.model_reasoning_effort,
            model_service_tier=chat.model_service_tier,
            active_turn_id=chat.active_turn_id,
            goal_enabled=chat.goal_enabled,
            goal=chat.goal,
            tokens_used=chat.tokens_used,
            token_usage=chat.token_usage,
            elapsed_seconds=chat.elapsed_seconds,
            running_since=chat.running_since,
            activity_at=chat.activity_at,
            last_active_at=last_active_at(chat),
            created_at=chat.created_at,
        )


class Chat(ChatSummary):
    messages: list[Message]
    older_before: UUID | None = None
    history_version: str | None = None
    notice: str | None = None
    notice_message_id: UUID | None = None

    @classmethod
    def from_model(cls, chat: ChatModel) -> "Chat":
        summary = ChatSummary.from_model(chat)
        notice, notice_message_id = chat_notice(chat)
        return cls(
            **summary.model_dump(),
            messages=[
                Message.model_validate(message)
                for message in chat.messages
                if not message.data.get("streaming")
            ],
            notice=notice,
            notice_message_id=notice_message_id,
        )


class Notification(BaseModel):
    id: UUID
    chat: ChatSummary
    body: str
    created_at: dt.datetime
    read_at: dt.datetime | None

    @classmethod
    def from_model(cls, notification: NotificationModel) -> "Notification":
        return cls(
            id=notification.id,
            chat=ChatSummary.from_model(notification.chat),
            body=notification.body,
            created_at=notification.created_at,
            read_at=notification.read_at,
        )


class AccountUsage(BaseModel):
    remaining_percent: int | None = None
    resets: int | None = None


class Sidebar(BaseModel):
    default_models: dict[str, str | None] = Field(default_factory=dict)
    pinned: list[ChatRow]
    active: list[ChatSummary]
    unread: list[Notification]
    read: list[Notification]
    read_count: int = 0
    account_usage: AccountUsage = Field(default_factory=AccountUsage)


class CreateLocation(BaseModel):
    name: str = Field(min_length=1, max_length=80, pattern=r"^[a-zA-Z0-9_-]+$")
    path: str = Field(min_length=1)


class UpdateLocation(BaseModel):
    path: str = Field(min_length=1)


class CreateProject(BaseModel):
    name: str = Field(min_length=1, max_length=80, pattern=r"^[a-zA-Z0-9_-]+$")
    description: str = Field(min_length=1, max_length=500)


class UpdateProject(BaseModel):
    description: str | None = Field(default=None, min_length=1, max_length=500)
    archived: bool | None = None


class CreateChat(BaseModel):
    kind: ChatKind
    title: str = Field(default="New chat", max_length=300)
    user_message: str | None = None
    attachments: list[str] = Field(default_factory=list)
    source_message_id: UUID | None = Field(
        default=None,
        description="Delegate a stored manager user message, copying its text and all attachments.",
    )
    m_context: str | None = None
    location_id: UUID | None = None
    project_id: UUID | None = None

    @model_validator(mode="after")
    def validate_delegation(self) -> "CreateChat":
        if self.source_message_id:
            if self.kind != ChatKind.BOT:
                raise ValueError("source_message_id is only valid for bot chats")
            if self.user_message is not None or self.attachments:
                raise ValueError(
                    "Provide source_message_id or new message content, not both"
                )
        if (
            self.kind == ChatKind.BOT
            and (self.user_message or self.attachments or self.source_message_id)
            and self.m_context is None
        ):
            raise ValueError("bot delegation requires m_context")
        return self


class CreateMessage(BaseModel):
    kind: MessageKind
    content: str = Field(min_length=1)
    data: dict[str, object] = Field(default_factory=dict)


class UpdateStatus(BaseModel):
    status: ChatStatus
    reason: str | None = Field(default=None, min_length=1, max_length=1000)


class UpdateChatLocation(BaseModel):
    location_id: UUID


class UpdateChat(BaseModel):
    model_config = ConfigDict(protected_namespaces=())
    title: str | None = Field(default=None, min_length=1, max_length=300)
    project_id: UUID | None = None
    pinned: bool | None = None
    archived: bool | None = None
    model: str | None = Field(default=None, max_length=200)
    model_reasoning_effort: str | None = Field(default=None, max_length=200)
    model_service_tier: str | None = Field(default=None, max_length=32)


class SetGoal(BaseModel):
    enabled: bool = True
    message_id: UUID | None = None


class CreateNotification(BaseModel):
    chat_id: UUID
    body: str = Field(min_length=1)


class ModelCombo(BaseModel):
    model: str = Field(min_length=1, max_length=200)
    effort: str | None = Field(default=None, min_length=1, max_length=200)
    service_tier: str | None = Field(default=None, min_length=1, max_length=32)


class SubmitMessage(BaseModel):
    request_id: str | None = Field(default=None, min_length=1, max_length=100)
    combo: ModelCombo | None = None
    text: str = ""
    attachments: list[str] = Field(default_factory=list)
    message_id: UUID | None = None
    source_message_id: UUID | None = Field(
        default=None,
        description="Delegate a stored manager user message, copying its text and all attachments.",
    )
    m_context: str | None = None

    @model_validator(mode="after")
    def has_content(self) -> "SubmitMessage":
        if self.request_id and (
            self.message_id or self.source_message_id or self.m_context is not None
        ):
            raise ValueError("request_id is only supported for direct messages")
        if self.message_id:
            if (
                self.text
                or self.attachments
                or self.m_context is not None
                or self.source_message_id
            ):
                raise ValueError("Provide message_id or new message content, not both")
        elif self.source_message_id:
            if self.text or self.attachments:
                raise ValueError(
                    "Provide source_message_id or new message content, not both"
                )
            if self.m_context is None:
                raise ValueError("bot delegation requires m_context")
        elif not self.text.strip() and not self.attachments:
            raise ValueError("Provide text, an attachment, or message_id")
        return self


class UploadAttachment(BaseModel):
    name: str = Field(min_length=1, max_length=255)
    media_type: str = Field(pattern=r"^image/(png|jpeg|gif|webp)$")
    data: str = Field(min_length=1)


class StartedTurn(BaseModel):
    chat: Chat
    turn_id: str
