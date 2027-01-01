import type { SidebarData } from "./types";

export const pinKeys = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
export const notificationKeys =
  "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";
export const visibleRead = (data: SidebarData) =>
  data.read.slice(0, Math.max(0, 50 - data.active.length - data.unread.length));

export function watchChatNotifications(
  read: () => void,
  browser: Pick<
    Window,
    "setInterval" | "clearInterval" | "addEventListener" | "removeEventListener"
  > = window,
  page: Pick<
    Document,
    "visibilityState" | "hasFocus" | "addEventListener" | "removeEventListener"
  > = document,
) {
  let timer: number | undefined;
  let viewing = false;
  const visible = () => page.visibilityState === "visible" && page.hasFocus();
  const schedule = () => {
    const next = visible();
    if (next === viewing) return;
    viewing = next;
    browser.clearInterval(timer);
    if (!viewing) return;
    read();
    timer = browser.setInterval(() => {
      if (visible()) read();
    }, 30_000);
  };
  schedule();
  page.addEventListener("visibilitychange", schedule);
  browser.addEventListener("focus", schedule);
  browser.addEventListener("blur", schedule);
  return () => {
    browser.clearInterval(timer);
    page.removeEventListener("visibilitychange", schedule);
    browser.removeEventListener("focus", schedule);
    browser.removeEventListener("blur", schedule);
  };
}
