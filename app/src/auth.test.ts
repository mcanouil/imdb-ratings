import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { checkSession, endSession, pollForSession, startDeviceFlow, type DeviceCode } from "./auth";

function response(status: number, body: unknown = {}): Response {
  return { status, ok: status >= 200 && status < 300, json: async () => body } as unknown as Response;
}

/** A minimal in-memory `Storage`, since the `node` test environment has no `localStorage`. */
function createLocalStorage(): Storage {
  const store = new Map<string, string>();
  return {
    getItem: (key: string) => store.get(key) ?? null,
    setItem: (key: string, value: string) => {
      store.set(key, value);
    },
    removeItem: (key: string) => {
      store.delete(key);
    },
    clear: () => {
      store.clear();
    },
    key: (index: number) => Array.from(store.keys())[index] ?? null,
    get length() {
      return store.size;
    },
  } as Storage;
}

beforeEach(() => {
  vi.stubGlobal("fetch", vi.fn());
  vi.stubGlobal("localStorage", createLocalStorage());
});

afterEach(() => {
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});

const fetchMock = () => globalThis.fetch as unknown as ReturnType<typeof vi.fn>;
const lastCall = () => fetchMock().mock.calls.at(-1) as [string, RequestInit];

const device: DeviceCode = {
  device_code: "dc",
  user_code: "ABCD-1234",
  verification_uri: "https://github.com/login/device",
  expires_in: 900,
  interval: 0.001,
};

describe("checkSession", () => {
  it("reports a live session and sends the cookie, not a token", async () => {
    fetchMock().mockResolvedValue(response(200, { login: "mcanouil", expiresAt: Date.now() + 1000 }));

    await expect(checkSession()).resolves.toBe("signedIn");
    const [url, init] = lastCall();
    expect(url).toBe("https://api.canouil.dev/session");
    expect(init.credentials).toBe("include");
    expect(init.headers).toBeUndefined();
  });

  it("reports signed out when the gateway has no session", async () => {
    fetchMock().mockResolvedValue(response(401, { error: "Not signed in." }));
    await expect(checkSession()).resolves.toBe("signedOut");
  });

  it("reports unreachable, not signed out, on a network failure or a gateway fault", async () => {
    fetchMock().mockRejectedValueOnce(new TypeError("Load failed"));
    await expect(checkSession()).resolves.toBe("unreachable");
    fetchMock().mockResolvedValueOnce(response(503));
    await expect(checkSession()).resolves.toBe("unreachable");
  });

  it("removes the token that an earlier version left on the device", async () => {
    localStorage.setItem("gh_session", JSON.stringify({ access_token: "gho_old" }));
    fetchMock().mockRejectedValue(new TypeError("Load failed"));
    await checkSession();
    expect(localStorage.getItem("gh_session")).toBeNull();
  });
});

describe("startDeviceFlow", () => {
  it("returns the device code when the verification address is https", async () => {
    fetchMock().mockResolvedValue(response(200, device));
    await expect(startDeviceFlow()).resolves.toEqual(device);
  });

  it("refuses a verification address that is not https", async () => {
    fetchMock().mockResolvedValue(response(200, { ...device, verification_uri: "javascript:alert(1)" }));
    await expect(startDeviceFlow()).rejects.toThrow("no https verification address");
  });
});

describe("pollForSession", () => {
  it("keeps polling while GitHub waits, and stores nothing on the device", async () => {
    fetchMock()
      .mockResolvedValueOnce(response(200, { error: "authorization_pending" }))
      .mockResolvedValueOnce(response(200, { login: "mcanouil", expiresAt: Date.now() + 60_000 }));

    await pollForSession(device);

    expect(fetchMock()).toHaveBeenCalledTimes(2);
    expect(lastCall()[1].credentials).toBe("include");
    expect(localStorage.length).toBe(0);
  });

  it("says the account is not authorised when the gateway refuses it", async () => {
    fetchMock().mockResolvedValue(response(403, { error: "not_authorised" }));
    await expect(pollForSession(device)).rejects.toThrow("This account is not authorised.");
  });

  it("reports any other refusal by name", async () => {
    fetchMock().mockResolvedValue(response(200, { error: "access_denied" }));
    await expect(pollForSession(device)).rejects.toThrow("Authorisation failed: access_denied.");
  });
});

describe("endSession", () => {
  it("asks the gateway to end the session", async () => {
    fetchMock().mockResolvedValue(response(200, { revoked: true }));

    await expect(endSession()).resolves.toBe(true);
    const [url, init] = lastCall();
    expect(url).toBe("https://api.canouil.dev/github/revoke");
    expect(init.method).toBe("POST");
    expect(init.credentials).toBe("include");
  });

  it("resolves false when the gateway cannot be reached", async () => {
    fetchMock().mockRejectedValue(new TypeError("Load failed"));
    await expect(endSession()).resolves.toBe(false);
  });
});
