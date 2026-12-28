import { GATEWAY_BASE } from "./config";
import { fetchOrThrow, isHttpsUrl } from "./util";

// The gateway owns the session.
// After sign-in, it keeps the GitHub token and sets a cookie that scripts
// cannot read. This app never holds a credential.

// Earlier versions stored the GitHub token under this key.
const LEGACY_SESSION_KEY = "gh_session";

interface SessionInfo {
  login: string;
  expiresAt: number;
}

function isSessionInfo(value: unknown): value is SessionInfo {
  const info = value as Partial<SessionInfo> | null;
  return typeof info?.login === "string" && typeof info.expiresAt === "number";
}

export type SessionCheck = "signedIn" | "signedOut" | "unreachable";

/**
 * Ask the gateway whether this browser has a live session.
 * "unreachable" covers a network failure and a gateway fault, so neither one
 * is reported as "signed out".
 * The call also removes the token that an earlier version left on the device.
 */
export async function checkSession(): Promise<SessionCheck> {
  localStorage.removeItem(LEGACY_SESSION_KEY);
  let res: Response;
  try {
    res = await fetch(`${GATEWAY_BASE}/session`, { credentials: "include" });
  } catch {
    return "unreachable";
  }
  if (res.status === 401) return "signedOut";
  if (!res.ok) return "unreachable";
  const info: unknown = await res.json().catch(() => null);
  return isSessionInfo(info) ? "signedIn" : "unreachable";
}

export interface DeviceCode {
  device_code: string;
  user_code: string;
  verification_uri: string;
  expires_in: number;
  interval: number;
}

export async function startDeviceFlow(): Promise<DeviceCode> {
  const res = await fetchOrThrow(`${GATEWAY_BASE}/github/device/code`, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
  });
  if (!res.ok) throw new Error(`Device-code request failed (HTTP ${res.status}).`);
  const device = (await res.json()) as DeviceCode;
  if (!isHttpsUrl(device.verification_uri)) {
    throw new Error("The device-code response has no https verification address.");
  }
  return device;
}

const sleep = (ms: number) => new Promise<void>((r) => setTimeout(r, ms));

/**
 * Poll the gateway until the user authorises the device.
 * The gateway then starts the session and sets its cookie on the answer.
 */
export async function pollForToken(device: DeviceCode): Promise<void> {
  let intervalMs = (device.interval || 5) * 1000;
  const deadline = Date.now() + device.expires_in * 1000;

  while (Date.now() < deadline) {
    await sleep(intervalMs);
    const res = await fetchOrThrow(`${GATEWAY_BASE}/github/token`, {
      method: "POST",
      credentials: "include",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ device_code: device.device_code }),
    });
    const data = (await res.json()) as unknown;

    if (res.ok && isSessionInfo(data)) return;
    const error = (data as { error?: unknown } | null)?.error;
    switch (error) {
      case "authorization_pending":
        break;
      case "slow_down":
        intervalMs += 5000;
        break;
      case "not_authorised":
        throw new Error("This account is not authorised.");
      default:
        if (typeof error === "string") throw new Error(`Authorisation failed: ${error}.`);
        if (!res.ok) throw new Error(`Authorisation failed (HTTP ${res.status}).`);
    }
  }
  throw new Error("Device code expired. Restart the login.");
}

/**
 * End the session at the gateway, which revokes the GitHub token and clears
 * the cookie.
 * This resolves false when the gateway could not be reached. The session then
 * stays open in this browser.
 */
export async function endSession(): Promise<boolean> {
  try {
    const res = await fetch(`${GATEWAY_BASE}/github/revoke`, { method: "POST", credentials: "include" });
    return res.ok;
  } catch {
    return false;
  }
}
