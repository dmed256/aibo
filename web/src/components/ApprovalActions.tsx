import { useState } from "react";
import { api } from "../api";
import type { Approval, ChatSummary } from "../types";

export function ApprovalActions({
  approval,
  chat,
}: {
  approval: Approval;
  chat: ChatSummary;
}) {
  const { approval_id: id, choices, decision } = approval;
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState("");
  if (decision) return <p>Decision: {choices[decision] ?? decision}</p>;
  if (!chat.pending_approval_ids?.includes(id)) return <p>No longer pending</p>;

  async function decide(key: string) {
    setBusy(true);
    setError("");
    try {
      await api.decide(id, key);
    } catch (reason) {
      setError(reason instanceof Error ? reason.message : "Decision failed");
      setBusy(false);
    }
  }

  return (
    <div aria-live="polite">
      {Object.entries(choices).map(([key, text]) => (
        <button key={key} disabled={busy} onClick={() => void decide(key)}>
          {text}
        </button>
      ))}
      {error && <p role="alert">{error}</p>}
    </div>
  );
}
