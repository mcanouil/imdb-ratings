import { describe, expect, it } from "vitest";
import { isHttpsUrl } from "./util";

describe("isHttpsUrl", () => {
  it("accepts an https URL", () => {
    expect(isHttpsUrl("https://github.com/login/device")).toBe(true);
  });

  it.each(["javascript:alert(1)", "http://github.com/login/device", "data:text/html,x", "github.com", ""])(
    "rejects %s",
    (value) => {
      expect(isHttpsUrl(value)).toBe(false);
    },
  );
});
