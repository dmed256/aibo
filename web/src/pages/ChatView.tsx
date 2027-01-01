import { isValidElement, memo, useState } from "react";
import ReactMarkdown from "react-markdown";
import { FiChevronRight } from "react-icons/fi";
import ImageGallery from "../components/ImageGallery";
import { Badge } from "../components/Badge";
import { ApprovalActions } from "../components/ApprovalActions";
import { MessageEvent } from "../components/MessageEvent";
import { CodeBlock } from "../components/CodeBlock";
import { ChatLink } from "../components/ChatLink";
import { markdownUrl } from "../markdownLinks";
import { CopyButton } from "../components/CopyButton";
import type { Approval, Chat, ChatSummary, Message } from "../types";
import { relativeTime } from "../utils";
import { publicChat } from "../state/workspace";
import {
  expandGroup,
  groupExpanded,
  eventDetails,
  eventText,
  messageId,
} from "./messageDetails";

function visible(message: Message) {
  return (
    ["user", "assistant", "error"].includes(message.kind) ||
    (message.kind === "event" && message.data?.event === "approval")
  );
}

function routineTurn(message: Message) {
  const turn = message.data?.turn as { status?: string } | undefined;
  return (
    message.kind === "event" &&
    (["Codex turn started", "Codex turn completed"].includes(message.content) ||
      ["turn_started", "turn/started"].includes(String(message.data?.event)) ||
      (message.data?.event === "turn/completed" &&
        turn?.status === "completed"))
  );
}

function MessageView({
  message,
  chat,
  onResend,
}: {
  message: Message;
  chat: ChatSummary;
  onResend?: (message: Message) => void;
}) {
  const internal = !visible(message);
  const details = internal ? eventDetails(message) : undefined;
  const role = internal
    ? "internal"
    : message.kind === "event"
      ? "approval"
      : message.kind === "assistant"
        ? chat.kind
        : message.kind;
  const sending = message.data?.submission_state === "sending";
  const failed = message.data?.submission_state === "failed";
  return (
    <article
      className={`message ${role}${sending ? " sending" : failed ? " send-failed" : ""}`}
      aria-busy={sending}
    >
      <div className="message-label">
        {internal ? (
          <span className="badge internal">
            {(details?.label ?? message.kind).toLowerCase()}
          </span>
        ) : message.kind !== "assistant" ? (
          <span className={`badge ${role}`}>{role}</span>
        ) : (
          <Badge chat={chat} />
        )}
        {message.created_at && (
          <time className="message-time" dateTime={message.created_at}>
            {relativeTime(message.created_at)}
          </time>
        )}
        <CopyButton
          text={details ? eventText(details) : message.content}
          label="copy message"
        />
      </div>
      <div className="message-content">
        {role === "user" && (
          <ImageGallery numbered images={message.attachments ?? []} />
        )}
        {role === "approval" ? (
          <>
            <pre>{message.content}</pre>
            <ApprovalActions approval={message.data as Approval} chat={chat} />
          </>
        ) : details ? (
          <MessageEvent details={details} />
        ) : (
          <ReactMarkdown
            urlTransform={markdownUrl}
            components={{
              pre: ({ children }) => {
                if (
                  !isValidElement<{ children?: string; className?: string }>(
                    children,
                  )
                )
                  return <pre>{children}</pre>;
                return (
                  <CodeBlock
                    text={String(children.props.children ?? "")}
                    language={children.props.className?.replace(
                      /^language-/,
                      "",
                    )}
                  />
                );
              },
              a: ChatLink,
              img: ({ src, alt }) =>
                typeof src === "string" && src ? (
                  <ImageGallery images={[{ url: src, name: alt || "Image" }]} />
                ) : null,
            }}
          >
            {message.content}
          </ReactMarkdown>
        )}
        {role !== "user" && <ImageGallery images={message.attachments ?? []} />}
        {failed && (
          <div className="send-status">
            <p>
              {typeof message.data?.submission_error === "string"
                ? message.data.submission_error
                : "Could not send message"}
            </p>
            {onResend && (
              <button onClick={() => onResend(message)}>
                [resend message]
              </button>
            )}
          </div>
        )}
      </div>
    </article>
  );
}

export function ChatView({
  chat,
  onResend,
}: {
  chat: Chat;
  onResend?: (message: Message) => void;
}) {
  return publicChat(chat) ? (
    <ChatMessages key={chat.id} chat={chat} onResend={onResend} />
  ) : null;
}

const ChatMessages = memo(
  function ChatMessages({
    chat,
    onResend,
  }: {
    chat: Chat;
    onResend?: (message: Message) => void;
  }) {
    // Keep expansion by item, not a group's changing position/first message.
    const [expanded, setExpanded] = useState<Set<string>>(() => new Set());
    const groups: Message[][] = [];
    const errorNotice = chat.messages.some(
      (message) =>
        message.kind === "error" && message.id === chat.notice_message_id,
    );
    for (const message of chat.messages.filter(
      (message) =>
        message.kind === "error" || message.id !== chat.notice_message_id,
    )) {
      if (routineTurn(message)) continue;
      const previous = groups.at(-1);
      if (!visible(message) && previous && !visible(previous[0]!))
        previous.push(message);
      else groups.push([message]);
    }
    return (
      <div className="messages">
        {groups.map((messages) => {
          const first = messages[0]!;
          if (visible(first))
            return (
              <MessageView
                key={first.id}
                message={first}
                chat={chat}
                onResend={onResend}
              />
            );
          return (
            <details
              className="hidden-messages"
              key={messageId(first)}
              open={groupExpanded(messages, expanded)}
              onToggle={(event) => {
                const open = event.currentTarget.open;
                setExpanded((previous) =>
                  expandGroup(previous, messages, open),
                );
              }}
            >
              <summary onMouseDown={(event) => event.preventDefault()}>
                <FiChevronRight aria-hidden="true" />
                {messages.length} hidden message
                {messages.length === 1 ? "" : "s"}
              </summary>
              <div className="hidden-message-body">
                {messages.map((message) => (
                  <MessageView key={message.id} message={message} chat={chat} />
                ))}
              </div>
            </details>
          );
        })}
        {chat.notice && !errorNotice && (
          <p
            className={`notice ${["error", "blocked"].includes(chat.status) ? "failure" : ""}`}
          >
            {chat.notice}
          </p>
        )}
        {!chat.messages.length && (
          <div className="empty">
            No messages yet. Write below to start this conversation.
          </div>
        )}
      </div>
    );
  },
  (previous, next) =>
    previous.onResend === next.onResend &&
    previous.chat.messages === next.chat.messages &&
    previous.chat.notice === next.chat.notice &&
    previous.chat.notice_message_id === next.chat.notice_message_id &&
    previous.chat.status === next.chat.status &&
    previous.chat.active === next.chat.active &&
    previous.chat.pending_approval_ids === next.chat.pending_approval_ids &&
    previous.chat.kind === next.chat.kind &&
    previous.chat.label === next.chat.label &&
    previous.chat.location === next.chat.location,
);
