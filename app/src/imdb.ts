import { GATEWAY_BASE } from "./config";
import { fetchOrThrow, SessionExpiredError, stripDiacritics } from "./util";

export interface ImdbSuggestion {
  id: string; // tt-prefixed
  title: string;
  year?: number;
  type?: string; // "feature", "TV series", ...
  cast?: string;
  poster?: string;
}

// One title as IMDb sends it. The gateway passes IMDb's JSON through, so every
// field is checked before use.
interface RawSuggestion {
  id?: unknown;
  l?: unknown;
  y?: unknown;
  q?: unknown;
  s?: unknown;
  i?: unknown;
}

const SEARCH_TIMEOUT_MS = 8000;

/** Lower-case words of a title, without diacritics or punctuation. */
export function buildQuery(title: string): string {
  return stripDiacritics(title)
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, " ")
    .trim();
}

const text = (value: unknown): string | undefined => (typeof value === "string" ? value : undefined);

function poster(i: unknown): string | undefined {
  if (Array.isArray(i)) return text(i[0]);
  return text((i as { imageUrl?: unknown } | null | undefined)?.imageUrl);
}

/** Search IMDb title suggestions through the gateway, which fetches them from IMDb as JSON. */
export async function searchImdb(title: string): Promise<ImdbSuggestion[]> {
  const query = buildQuery(title);
  if (!query) return [];

  let res: Response;
  try {
    res = await fetchOrThrow(`${GATEWAY_BASE}/imdb/suggest?${new URLSearchParams({ q: query })}`, {
      credentials: "include",
      signal: AbortSignal.timeout(SEARCH_TIMEOUT_MS),
    });
  } catch (e) {
    if (e instanceof DOMException && e.name === "TimeoutError") throw new Error("IMDb suggestion request timed out");
    throw e;
  }
  if (res.status === 401) throw new SessionExpiredError("Your session has ended. Sign in again.");
  if (!res.ok) throw new Error(`IMDb suggestion request failed (HTTP ${res.status}).`);

  const payload = (await res.json()) as { d?: RawSuggestion[] } | null;
  const items: ImdbSuggestion[] = [];
  for (const r of Array.isArray(payload?.d) ? payload.d : []) {
    if (typeof r.id !== "string" || !r.id.startsWith("tt") || typeof r.l !== "string") continue;
    items.push({
      id: r.id,
      title: r.l,
      year: typeof r.y === "number" ? r.y : undefined,
      type: text(r.q),
      cast: text(r.s),
      poster: poster(r.i),
    });
  }
  return items;
}
