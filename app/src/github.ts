import { GATEWAY_BASE } from "./config";
import type { TicketFields } from "./parseTicket";
import { fetchOrThrow } from "./util";

export interface CommitResult {
  html_url: string | null;
  verified: boolean;
}

/** Keep a value on one line and comma-free so it cannot break out of its CSV field. */
function csvField(value: string): string {
  return value.replace(/[\r\n,]+/g, " ").trim();
}

/** Build a CSV row "YYYY-MM-DD HH:MM,room,THEATRE,ttID" with single-line, comma-free fields. */
export function buildRow(fields: TicketFields, imdbId: string): string {
  const date = csvField(fields.date);
  const time = csvField(fields.time);
  const room = fields.room.replace(/\D/g, "");
  const theatre = csvField(fields.theatre).toUpperCase();
  // IMDb ids are "tt" followed by digits; keep only that leading shape so a crafted
  // suggestion payload cannot smuggle a comma or newline (extra columns / rows).
  const id = imdbId.match(/^tt\d+/)?.[0] ?? "";
  return `${date} ${time},${room},${theatre},${id}`;
}

/**
 * Raised when the gateway reports no live session.
 * The gateway ends a session seven days after sign-in, so this
 * is a routine outcome rather than a fault, and the app returns to the gate.
 */
export class SessionExpiredError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "SessionExpiredError";
  }
}

/**
 * Commit the row via the gateway.
 * The gateway commits with the GitHub token of the session, so GitHub signs
 * the commit (Verified) and attributes it to the owner. The browser sends only
 * the session cookie.
 */
export async function commit(row: string): Promise<CommitResult> {
  const res = await fetchOrThrow(`${GATEWAY_BASE}/github/commit`, {
    method: "POST",
    credentials: "include",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ row }),
  });
  if (!res.ok) {
    let detail = `HTTP ${res.status}`;
    try {
      const body = (await res.json()) as { error?: string };
      if (body.error) detail = body.error;
    } catch {
      // non-JSON error body; keep the status code
    }
    if (res.status === 401) throw new SessionExpiredError(detail);
    throw new Error(`Commit failed: ${detail}`);
  }
  return (await res.json()) as CommitResult;
}
