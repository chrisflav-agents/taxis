/**
 * The URL to link to for a value that came from stored data (an artifact's display URL), or
 * `undefined` when it is not an absolute `http`/`https` URL.
 *
 * An artifact's payload is whatever its author sent, so its URL may carry any scheme; `javascript:`
 * and `data:` links do not belong in the page, and a relative URL would resolve against the tracker.
 */
export function webUrl(url: string | undefined | null): string | undefined {
  if (!url) return undefined;
  let parsed: URL;
  try {
    parsed = new URL(url);
  } catch {
    return undefined;
  }
  return parsed.protocol === "http:" || parsed.protocol === "https:" ? url : undefined;
}
