import { useEffect, useState } from "react";
import { api } from "../api";
import { watchChatNotifications } from "../notifications";
import type { Workspace } from "../state/workspace";
import type { ChatRow } from "../types";

export function useWorkspaceEvents(
  workspace: Workspace,
  viewedChatId: string | null | undefined,
  report: (error: unknown) => void,
) {
  const [connected, setConnected] = useState(false);
  useEffect(() => {
    const id = viewedChatId;
    if (!id) return;
    return watchChatNotifications(() => {
      void api
        .readChatNotifications(id)
        .then(() => workspace.refresh())
        .catch(report);
    });
  }, [viewedChatId, workspace, report]);

  useEffect(() => {
    void workspace.refresh();
    let socket: WebSocket | null = null;
    let reconnect: number | null = null;
    let refresh: number | null = null;
    let stopped = false;
    const connect = () => {
      const next = new WebSocket(
        `${location.protocol === "https:" ? "wss:" : "ws:"}//${location.host}/api/events`,
      );
      socket = next;
      const current = () => !stopped && socket === next;
      next.addEventListener("open", () => {
        if (current()) {
          setConnected(true);
          void workspace.reconnect();
        }
      });
      next.addEventListener("message", (message) => {
        if (!current()) return;
        try {
          const event = JSON.parse(String(message.data)) as {
            kind?: string;
            pinned?: ChatRow[];
          };
          if (event?.kind === "pins_reordered" && Array.isArray(event.pinned)) {
            workspace.updatePins(event.pinned);
            return;
          }
          if (workspace.titleEvent(event)) {
            return;
          }
        } catch {
          /* Reconcile malformed events. */
        }
        if (current() && refresh === null)
          refresh = window.setTimeout(() => {
            refresh = null;
            if (current()) void workspace.refresh();
          }, 80);
      });
      next.addEventListener("close", () => {
        if (current()) {
          setConnected(false);
          reconnect = window.setTimeout(connect, 1000);
        }
      });
      next.addEventListener("error", () => {
        if (current()) next.close();
      });
    };
    connect();
    return () => {
      stopped = true;
      socket?.close();
      if (reconnect !== null) window.clearTimeout(reconnect);
      if (refresh !== null) window.clearTimeout(refresh);
    };
  }, [workspace]);

  return { connected };
}
