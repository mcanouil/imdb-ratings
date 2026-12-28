import { afterEach, describe, expect, it, vi } from "vitest";
import { buildQuery, searchImdb } from "./imdb";
import { SessionExpiredError } from "./util";

afterEach(() => {
  vi.unstubAllGlobals();
});

function stubFetch(status: number, body: unknown): ReturnType<typeof vi.fn> {
  const mock = vi.fn().mockResolvedValue({ ok: status >= 200 && status < 300, status, json: async () => body } as Response);
  vi.stubGlobal("fetch", mock);
  return mock;
}

describe("buildQuery", () => {
  it("keeps every word of the title, in lower case", () => {
    expect(buildQuery("LE VERTIGE VF")).toBe("le vertige vf");
    expect(buildQuery("28 ans plus tard")).toBe("28 ans plus tard");
  });

  it("strips diacritics and punctuation", () => {
    expect(buildQuery("Amélie")).toBe("amelie");
    expect(buildQuery("Mission: Impossible")).toBe("mission impossible");
  });

  it("returns empty for blank input", () => {
    expect(buildQuery("   ")).toBe("");
  });
});

describe("searchImdb", () => {
  it("asks the gateway with the session cookie and maps the titles", async () => {
    const fetchMock = stubFetch(200, {
      d: [
        {
          id: "tt0234215",
          l: "The Matrix Reloaded",
          y: 2003,
          q: "feature",
          s: "Keanu Reeves",
          i: { imageUrl: "https://m.media-amazon.com/p.jpg" },
        },
        { id: "nm0000206", l: "Keanu Reeves" },
        { id: "tt1", l: 42 },
      ],
    });

    await expect(searchImdb("The Matrix: Reloaded")).resolves.toEqual([
      {
        id: "tt0234215",
        title: "The Matrix Reloaded",
        year: 2003,
        type: "feature",
        cast: "Keanu Reeves",
        poster: "https://m.media-amazon.com/p.jpg",
      },
    ]);
    const [url, init] = fetchMock.mock.calls[0] as [string, RequestInit];
    expect(url).toBe("https://api.canouil.dev/imdb/suggest?q=the+matrix+reloaded");
    expect(init.credentials).toBe("include");
  });

  it("drops fields of the wrong type instead of passing them to the page", async () => {
    stubFetch(200, { d: [{ id: "tt2", l: "Dune", y: { a: 1 }, q: ["x"], s: 7, i: { imageUrl: 3 } }] });
    await expect(searchImdb("dune")).resolves.toEqual([
      { id: "tt2", title: "Dune", year: undefined, type: undefined, cast: undefined, poster: undefined },
    ]);
  });

  it("gives up with a readable error when the gateway does not answer in time", async () => {
    vi.stubGlobal("fetch", vi.fn().mockRejectedValue(new DOMException("timed out", "TimeoutError")));
    await expect(searchImdb("dune")).rejects.toThrow("IMDb suggestion request timed out");
  });

  it("does not call the gateway for a blank title", async () => {
    const fetchMock = stubFetch(200, { d: [] });
    await expect(searchImdb("  ")).resolves.toEqual([]);
    expect(fetchMock).not.toHaveBeenCalled();
  });

  it("raises SessionExpiredError when the gateway has no session, and a plain error otherwise", async () => {
    stubFetch(401, { error: "Not signed in." });
    await expect(searchImdb("dune")).rejects.toBeInstanceOf(SessionExpiredError);
    stubFetch(502, { error: "IMDb request failed." });
    await expect(searchImdb("dune")).rejects.not.toBeInstanceOf(SessionExpiredError);
  });
});
