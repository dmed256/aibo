import type { ChatRow } from "../types";

export function StatusDot({ chat }: { chat: ChatRow }) {
  const waiting = !!chat.pending_approval_ids?.length;
  if (
    !waiting &&
    !chat.active &&
    !["error", "interrupted", "cancelled", "blocked"].includes(chat.status)
  )
    return null;
  return (
    <span
      className={`status-dot ${waiting ? "waiting" : chat.active ? "active" : "failed"}`}
      aria-label={waiting ? "Waiting for approval" : chat.status}
    >
      ●
    </span>
  );
}

export function Badge({
  chat,
  onSwap,
  contextName,
}: {
  chat: ChatRow | null;
  onSwap?: () => void;
  contextName?: string;
}) {
  const className = `badge chat-badge ${chat?.kind ?? "manager"}`;
  const context =
    contextName ?? (chat?.kind === "bot" ? chat.location?.name : null);
  const contents = (
    <>
      <span className="badge-identity">
        {chat && <StatusDot chat={chat} />}
        {chat?.label ?? "m"}
      </span>
      {context && <span className="badge-location">{context}</span>}
    </>
  );
  return onSwap ? (
    <button
      className={`${className} badge-switch`}
      onClick={onSwap}
      aria-label={`Switch to ${chat?.kind === "bot" ? "manager" : "bot"}`}
      title="Switch recipient · M-/"
    >
      {contents}
    </button>
  ) : (
    <span className={className}>{contents}</span>
  );
}
