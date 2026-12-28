/** Remove diacritics so OCR'd "février"/"fevrier" and "Amélie"/"Amelie" compare equal. */
export function stripDiacritics(input: string): string {
  return input.normalize("NFD").replace(/\p{Diacritic}/gu, "");
}

/** Best-effort human message from an unknown thrown value. */
export function errorMessage(e: unknown): string {
  return e instanceof Error ? e.message : String(e);
}

/**
 * `fetch` that turns a network/CORS-level failure into a clear, actionable error.
 * A blocked or unreachable request throws `TypeError` ("Load failed" in WebKit)
 * which never reaches an `!res.ok` check, so translate it before it surfaces raw.
 */
export async function fetchOrThrow(input: RequestInfo | URL, init?: RequestInit): Promise<Response> {
  try {
    return await fetch(input, init);
  } catch (e) {
    if (e instanceof TypeError) {
      throw new Error("Could not reach the server (network or CORS). Check your connection and try again.");
    }
    throw e;
  }
}

/**
 * True only when `value` parses as an `https:` URL. Used to reject other
 * schemes (for example `javascript:`) before a value becomes a link target.
 */
export function isHttpsUrl(value: string): boolean {
  try {
    return new URL(value).protocol === "https:";
  } catch {
    return false;
  }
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
