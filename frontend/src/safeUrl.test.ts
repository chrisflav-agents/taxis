import { describe, expect, it } from "vitest";
import { webUrl } from "./safeUrl";

describe("webUrl", () => {
  it("keeps http and https URLs", () => {
    expect(webUrl("https://github.com/o/r/pull/7")).toBe("https://github.com/o/r/pull/7");
    expect(webUrl("http://ci.example/build/3")).toBe("http://ci.example/build/3");
  });

  it("drops other schemes", () => {
    expect(webUrl("javascript:alert(1)")).toBeUndefined();
    expect(webUrl(" JavaScript:alert(1)")).toBeUndefined();
    expect(webUrl("data:text/html,<script>alert(1)</script>")).toBeUndefined();
    expect(webUrl("vbscript:x")).toBeUndefined();
  });

  it("drops relative and empty URLs", () => {
    expect(webUrl("/api/me")).toBeUndefined();
    expect(webUrl("")).toBeUndefined();
    expect(webUrl(undefined)).toBeUndefined();
  });
});
