import { describe, expect, it } from "vitest";
import { routePath, startsNewPage } from "./routeScroll";

describe("routePath", () => {
  it("drops the hash prefix and the query", () => {
    expect(routePath("#/issues/3?notif=4")).toBe("issues/3");
    expect(routePath("#issues")).toBe("issues");
    expect(routePath("#/issues/3/")).toBe("issues/3");
  });
});

describe("startsNewPage", () => {
  it("is a new page when opening another issue", () => {
    expect(startsNewPage("#/issues/3", "#/issues/7")).toBe(true);
  });

  it("is a new page when going from the list to an issue", () => {
    expect(startsNewPage("#/issues?parent=3", "#/issues/7")).toBe(true);
  });

  it("is a new page when going to an issue's edit form", () => {
    expect(startsNewPage("#/issues/3", "#/issues/3/edit")).toBe(true);
  });

  // Filters and sort live in the query; changing them should not throw away the reader's place.
  it("is the same page when only the query changes", () => {
    expect(startsNewPage("#/issues?state=open", "#/issues?state=closed")).toBe(false);
    expect(startsNewPage("#/issues/3?notif=9", "#/issues/3")).toBe(false);
  });
});
