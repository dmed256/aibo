import { useState } from "react";
import { api } from "../api";
import type { Approval } from "../types";

interface Props {
  approvals: Approval[];
  report: (error: unknown) => void;
}

export function ApprovalPanel({ approvals, report }: Props) {
  const [pending, setPending] = useState<string | null>(null);

  async function decide(id: string, decision: string) {
    setPending(id);
    try {
      await api.decide(id, decision);
    } catch (error) {
      report(error);
    } finally {
      setPending(null);
    }
  }

  return (
    <section
      className="approvals"
      aria-label="Pending approvals"
      aria-live="polite"
    >
      {approvals.map(({ id, label, title, details, choices }) => (
        <article key={id}>
          <strong>
            {label} needs approval · {title}
          </strong>
          <pre>{details}</pre>
          {Object.entries(choices).map(([decision, text]) => (
            <button
              key={decision}
              disabled={pending !== null}
              onClick={() => void decide(id, decision)}
            >
              {text}
            </button>
          ))}
        </article>
      ))}
    </section>
  );
}
