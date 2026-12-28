import { GATEWAY_BASE } from "./config";
import { SessionExpiredError } from "./github";
import { fetchOrThrow, stripDiacritics } from "./util";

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
  y?: number;
  q?: string;
  s?: string;
  i?: [string, number, number] | { imageUrl: string };
}

/** Lower-case words of a title, without diacritics or punctuation. */
export function buildQuery(title: string): string {
  return stripDiacritics(title)
    .toLowerCase()
    .replace(/[^a-z0-9 ]+/g, " ")
    .trim()
    .split(/\s+/)
    .filter(Boolean)
    .join(" ");
}

function poster(i: RawSuggestion["i"]): string | undefined {
  if (!i) return undefined;
  return Array.isArray(i) ? i[0] : i.imageUrl;
}

/** Search IMDb title suggestions through the gateway, which fetches them from IMDb as JSON. */
export async function searchImdb(title: string): Promise<ImdbSuggestion[]> {
  const query = buildQuery(title);
  if (!query) return [];

  const res = await fetchOrThrow(`${GATEWAY_BASE}/imdb/suggest?${new URLSearchParams({ q: query })}`, {
    credentials: "include",
  });
  if (res.status === 401) throw new SessionExpiredError("Your session has ended. Sign in again.");
  if (!res.ok) throw new Error(`IMDb suggestion request failed (HTTP ${res.status}).`);

  const payload = (await res.json()) as { d?: RawSuggestion[] } | null;
  const items: ImdbSuggestion[] = [];
  for (const r of Array.isArray(payload?.d) ? payload.d : []) {
    if (typeof r.id !== "string" || !r.id.startsWith("tt") || typeof r.l !== "string") continue;
    items.push({ id: r.id, title: r.l, year: r.y, type: r.q, cast: r.s, poster: poster(r.i) });
  }
  return items;
}
