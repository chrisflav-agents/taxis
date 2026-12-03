// Where a page starts when you arrive at it.
//
// Routing is by hash, and the browser does not scroll for a hash that names no element — so every
// page used to open at whatever offset the previous one had been scrolled to. Following a child
// from far down an issue's children list landed somewhere in the middle of the child. A new page
// starts at its top instead.
//
// What counts as a new page is the path alone. The query carries view state — the list's filters,
// sort and page — and changing those is still the same page, so it keeps its place.

/** The path of a hash route, without the leading "#/" or any "?query": "#/issues/3?x=1" -> "issues/3". */
export function routePath(hash: string): string {
  return hash.replace(/^#\/?/, "").split("?")[0].replace(/\/+$/, "");
}

/** Whether moving from one route to the next arrives at a different page, which starts at the top. */
export function startsNewPage(prev: string, next: string): boolean {
  return routePath(prev) !== routePath(next);
}
