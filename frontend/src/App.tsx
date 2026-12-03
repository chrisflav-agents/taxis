import { Suspense, lazy, useEffect, useLayoutEffect, useRef, useState } from "react";
import type { Actor, Session } from "./types";
import { api, paths } from "./api";
import { cachedGet, invalidateCache } from "./cache";
import { setCurrentActor } from "./offline";
import { startsNewPage } from "./routeScroll";
import { IssueList } from "./components/IssueList";
import { AccessGate, LoginBar } from "./components/Login";
import { NotificationBell } from "./components/NotificationBell";
import { OfflineIndicator } from "./components/OfflineIndicator";
import { ThemeToggle } from "./components/ThemeToggle";
import {
  AdminSkeleton, GraphSkeleton, IssueFormSkeleton, IssueSkeleton, LabelsSkeleton,
  NotificationsSkeleton, ReposSkeleton, TokensSkeleton,
} from "./components/PageSkeleton";

// Views away from the issue list load on demand: the graphs in particular pull in their own
// layout and canvas code, which nobody browsing issues should have to download first.
const GraphView = lazy(() => import("./components/Graph").then((m) => ({ default: m.GraphView })));
const RepoGraphView = lazy(() => import("./components/RepoGraph").then((m) => ({ default: m.RepoGraphView })));
const LabelsPage = lazy(() => import("./components/Labels").then((m) => ({ default: m.LabelsPage })));
const Admin = lazy(() => import("./components/Admin").then((m) => ({ default: m.Admin })));
const TokensPage = lazy(() => import("./components/Tokens").then((m) => ({ default: m.TokensPage })));
const NotificationsPage = lazy(() =>
  import("./components/NotificationsPage").then((m) => ({ default: m.NotificationsPage })));
// Also opened as a modal from the issue list and the detail view, both of which load it lazily —
// so this route must too, or the static import here would pull it back into the entry chunk and
// undo the split for all three.
const IssueForm = lazy(() => import("./components/IssueForm").then((m) => ({ default: m.IssueForm })));
// The detail view is a third of the application's code — the timeline, the inline editors, the
// history diffs and the attachment plumbing — and it was the one route still loaded up front. Its
// data is prefetched from the URL before React mounts, so the chunk arrives alongside the response
// it will render rather than after it.
const IssueDetail = lazy(() => import("./components/IssueDetail").then((m) => ({ default: m.IssueDetail })));

// The same mark as the favicon, so the tab and the page agree on what this is. Drawn here rather
// than loaded from /icon.svg: it is smaller inline than the request would be.
function Turnstile() {
  return (
    <svg viewBox="0 0 32 32" width="19" height="19" aria-hidden="true">
      <rect width="32" height="32" rx="7" fill="var(--accent)" />
      <g fill="var(--accent-fg)">
        <rect x="10" y="7.5" width="3.6" height="17" rx="1.8" />
        <rect x="10" y="14.2" width="12" height="3.6" rx="1.8" />
      </g>
    </svg>
  );
}

// Minimal hash-based routing to avoid a router dependency.
function useHashRoute(): string {
  const [hash, setHash] = useState(window.location.hash || "#/issues");
  useEffect(() => {
    const onChange = () => setHash(window.location.hash || "#/issues");
    window.addEventListener("hashchange", onChange);
    return () => window.removeEventListener("hashchange", onChange);
  }, []);
  // A new page starts at its top rather than at the previous page's scroll offset. Layout effect,
  // so the first paint of the new page is already at the top instead of flashing mid-screen.
  const previous = useRef(hash);
  useLayoutEffect(() => {
    if (startsNewPage(previous.current, hash)) window.scrollTo(0, 0);
    previous.current = hash;
  }, [hash]);
  return hash;
}

export function App() {
  const route = useHashRoute();
  const [me, setMe] = useState<Actor | null>(null);
  const [auth, setAuth] = useState<Session | null>(null);
  const [meLoaded, setMeLoaded] = useState(false);
  // Arriving anywhere with a "?notif=N" query (e.g. from a notification row's link) surfaces a
  // banner that stays up across navigation — to a different issue, the issue list, anywhere —
  // until the user explicitly dismisses it or resolves it, not just while on that one page.
  const [activeNotifId, setActiveNotifId] = useState<number | null>(null);

  // One request answers both halves of the top bar: who you are, and — when you are nobody — which
  // sign-in buttons exist.
  //
  // `maxAge` is the difference between the two callers. On mount, the answer fetched moments ago
  // by the page itself is the answer — asking again is a second request for a fact that cannot
  // have changed in the time it took the bundle to arrive, which on a slow link is exactly when a
  // spare round trip is least affordable. After a sign-in or sign-out it is precisely what has
  // changed, so that path insists on a fresh read.
  // A session we could not re-read is not a session. Clearing `me` alone used to leave `auth`
  // holding the *previous* answer, `canRead: true` included — so on a private instance, signing
  // out and then failing to re-read the session (a restart, a dropped connection) left the
  // application unlocked for a browser that no longer had a cookie: full navigation, and every
  // view rendering the 401 it got instead of the sign-in screen.
  //
  // What is kept is what the request could not have changed — that the instance is private — and
  // what is dropped is the claim that this browser may read it. A first load that fails has no
  // previous answer to fall back to and stays `null`, exactly as it did.
  const loadSession = (maxAgeMs: number) =>
    cachedGet(paths.session, api.session, maxAgeMs)
      .then((s) => { setAuth(s); setMe(s.actor); })
      .catch(() => {
        setMe(null);
        setAuth((prev) => (prev ? { ...prev, actor: null, canRead: !prev.private } : null));
      })
      .finally(() => setMeLoaded(true));
  const refreshMe = () => loadSession(0);

  useEffect(() => { loadSession(60_000); }, []);

  // Cached responses are scoped to whoever was signed in when they were fetched — issue reads are
  // visibility-filtered per actor — so a sign-in or sign-out throws the whole cache away rather
  // than letting the next view paint the previous session's data.
  const lastIdentity = useRef<number | null | undefined>(undefined);
  useEffect(() => {
    if (!meLoaded) return;
    const identity = me?.id ?? null;
    if (lastIdentity.current !== undefined && lastIdentity.current !== identity) invalidateCache();
    lastIdentity.current = identity;
    // The offline queue is scoped to whoever made the writes in it, for the same reason the cache
    // is thrown away here: a browser outlives a session. This is also what releases a queue left
    // over from a previous session — it waits for the answer to this request rather than sending
    // somebody's work under whatever account happens to be signed in now.
    setCurrentActor(identity);
  }, [me?.id, meLoaded]);

  // e.g. "#/issues/3/edit" -> ["issues", "3", "edit"]; a trailing "?..." (view-state query params,
  // e.g. "#/issues?parent=7") is stripped before splitting into path segments.
  const [pathPart, queryPart] = route.replace(/^#\/?/, "").split("?");
  const segments = pathPart.split("/").filter(Boolean);
  const top = segments[0] ?? "issues";
  const navClass = (t: string) => (top === t ? "active" : "");
  // The active tab is styled, but styling is not something a screen reader can hear.
  const navCurrent = (t: string) => (top === t ? ("page" as const) : undefined);

  // Pick up a "notif" query param from wherever it appears, mark it read, and immediately strip it
  // from the URL — its only job is to seed `activeNotifId`, after which the banner's lifetime is
  // fully decoupled from the URL (so it survives further navigation, unlike a URL-derived flag).
  useEffect(() => {
    const nidRaw = new URLSearchParams(queryPart ?? "").get("notif");
    if (nidRaw == null) return;
    const nid = Number(nidRaw);
    if (Number.isNaN(nid)) return;
    setActiveNotifId(nid);
    api.markNotificationRead(nid).catch(() => {});
    const stripped = `#/${pathPart}`;
    if (window.location.hash !== stripped) history.replaceState(null, "", stripped);
  }, [route]);

  const dismissNotifBanner = () => setActiveNotifId(null);
  // Just navigates — doesn't dismiss or resolve the notification, so the banner keeps showing
  // (e.g. on the notifications list itself) until the user acts on it or dismisses it explicitly.
  const goToNotifications = () => { window.location.hash = "#/notifications"; };
  const markNotifDone = () => {
    if (activeNotifId != null) api.markNotificationDone(activeNotifId).catch(() => {});
    setActiveNotifId(null);
    // The natural next step when working through a queue of notifications.
    window.location.hash = "#/notifications";
  };

  // A private instance you may not read has nothing to route to: every view below would mount, ask
  // for data and be told 401. So the gate replaces the whole of `main` rather than being a state
  // any one view knows how to be in.
  //
  // It waits for the session, so an anonymous visitor to a private instance gets the issue list in
  // its loading state for one round trip first. That is the ordering the top bar already accepts
  // deliberately (see the note on `main` below), and `/session` is the first request the page
  // makes — so the list is still waiting on its own reads when the gate replaces it, and what
  // shows in between is an empty list rather than an error.
  const locked = !!auth && auth.private && !auth.canRead;

  let view;
  if (top === "graph") view = <GraphView />;
  else if (top === "repos") view = <RepoGraphView />;
  else if (top === "labels") view = <LabelsPage me={me} />;
  else if (top === "notifications") view = <NotificationsPage me={me} />;
  else if (top === "tokens") view = <TokensPage me={me} />;
  else if (top === "admin") view = me?.admin ? <Admin /> : <div className="panel muted">Admin access required. Sign in as an administrator.</div>;
  else if (top === "issues" && segments[1] === "new") view = <IssueForm me={me} />;
  else if (top === "issues" && segments[1]) view = <IssueDetail id={Number(segments[1])} me={me} />;
  else view = <IssueList me={me} />;

  // What stands in for a view while its chunk is downloading. Every view above except the issue
  // list and the issue detail is loaded on demand, so this fallback is what a reader sees for the
  // whole of that download — and a bare "Loading…" there is exactly why those pages appeared to
  // arrive all at once, however carefully the view itself filled in afterwards. The skeletons draw
  // the page's real heading and its layout, so only the data is ever actually missing.
  let fallback;
  if (top === "graph") fallback = <GraphSkeleton />;
  else if (top === "repos") fallback = <ReposSkeleton />;
  else if (top === "labels") fallback = <LabelsSkeleton />;
  else if (top === "notifications") fallback = <NotificationsSkeleton />;
  else if (top === "tokens") fallback = <TokensSkeleton />;
  else if (top === "admin") fallback = <AdminSkeleton />;
  else if (top === "issues" && segments[1] === "new") fallback = <IssueFormSkeleton />;
  else if (top === "issues" && segments[1]) fallback = <IssueSkeleton id={Number(segments[1])} />;
  else fallback = null;

  return (
    <>
      {/* The bar carries only the surfaces you move between while working. Everything that belongs
          to your account — tokens, admin, the API reference, signing out — is behind the account
          control on the right, which also keeps the bar the same width signed in or out. */}
      {/* The bar's rule and background span the window, but its contents sit in the same column the
          page below uses — otherwise the wordmark and the account button hang off the far edges
          while everything they belong to is centred. */}
      <header className="topbar">
        <div className="topbar-inner">
          <a className="wordmark" href="#/issues" aria-label="taxis — all issues">
            <Turnstile />
            <span>taxis</span>
          </a>
          {/* Every one of these leads somewhere the gate would replace, and the bell below would
              ask for a count it will not be given — so a locked instance offers neither. What is
              left is the account control, which is the only thing that can change the situation. */}
          {!locked && (
            <nav aria-label="Main">
              <a className={navClass("issues")} aria-current={navCurrent("issues")} href="#/issues">Issues</a>
              <a className={navClass("graph")} aria-current={navCurrent("graph")} href="#/graph">Graph</a>
              <a className={navClass("repos")} aria-current={navCurrent("repos")} href="#/repos">Repos</a>
              <a className={navClass("labels")} aria-current={navCurrent("labels")} href="#/labels">Labels</a>
            </nav>
          )}
          <div className="spacer" />
          {/* Renders nothing at all while there is a connection and nothing queued, which is the
              ordinary case — it is here to say what is *not* on the server yet. */}
          <OfflineIndicator />
          {meLoaded && !locked && <NotificationBell me={me} active={top === "notifications"} />}
          <ThemeToggle />
          {meLoaded && <LoginBar me={me} auth={auth} onChange={refreshMe} />}
        </div>
      </header>
      {activeNotifId != null && (
        <div className="notif-banner">
          <span className="small">You're here from a notification.</span>
          <span className="row" style={{ marginLeft: "auto" }}>
            <button onClick={goToNotifications}>← Back</button>
            <button className="primary" onClick={markNotifDone}>Mark as done</button>
            <button onClick={dismissNotifBanner}>Dismiss</button>
          </span>
        </div>
      )}
      {/* Keying on the auth identity remounts the view whenever the user signs in or out, so it
          re-fetches and never shows data from the previous session.

          The view is *not* gated on `/me` having answered. Nothing it reads needs the answer —
          every request carries the session cookie, and the server resolves the actor from it — so
          waiting only meant staring at "Loading…" for a round trip before the page was even asked
          for. Until `/me` lands the view renders as a signed-out reader would see it, which costs
          the edit affordances a moment's delay and buys the whole page appearing at once. */}
      <main key={me ? `actor-${me.id}` : "anon"}>
        {/* Keyed on the route so switching pages swaps to that page's skeleton rather than
            holding the previous page on screen until the new one is ready. */}
        {locked
          ? <AccessGate auth={auth!} onChange={refreshMe} />
          : <Suspense key={top} fallback={fallback}>{view}</Suspense>}
      </main>
    </>
  );
}
