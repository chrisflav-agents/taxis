import Taxis.Server.Handlers

/-!
# HTTP server

Wires the router into `Std.Http`'s async HTTP/1.1 server. The handler reads the body, runs the
API in `IO`, maps database validation failures (raised as tagged `IO.Error`s) to `422`, and any
other exception to `500`, so a handler bug never takes the connection down silently.
-/

open Std.Http Std.Http.Server Std.Async Std.Net Lean

namespace Taxis.Server

/-- The `Std.Http` handler value: just the shared application context. -/
structure AppHandler where
  ctx : AppContext

/-- Run the API pipeline in `IO`, converting both error channels to an `ApiResponse`.
    Resolves the authenticated actor from the session cookie before dispatching. -/
def runApi (ctx : AppContext) (req : Req) : IO ApiResponse := do
  try
    let req ← resolveActor ctx req
    match ← (dispatch ctx req).run with
    | .ok r => pure r
    | .error e => pure e.toResponse
  catch ioErr =>
    match Db.validationMessage? ioErr with
    | some m => pure (ApiError.unprocessable m).toResponse
    | none => pure (ApiError.server (toString ioErr)).toResponse

/-- Look up a request header by name, case-insensitively. -/
def headerValue (r : Request Body.Stream) (name : String) : Option String :=
  (Header.Name.ofString? name).bind (r.line.headers.get? ·) |>.map toString

/-- Who a request is from, as limits per client count them: the connection's peer, or — when that
    is one of `trustedProxies` — the client it forwards for (`Http.clientAddr`). -/
def clientOf (config : Config) (r : Request Body.Stream) : Option String :=
  (r.extensions.get Server.RemoteAddr).map fun peer =>
    let forwarded := (Header.Name.ofString? "x-forwarded-for").bind (r.line.headers.getAll? ·)
      |>.map (·.map toString) |>.getD #[]
    Http.clientKey (Http.clientAddr config.trustedProxies peer.addr.ipAddr forwarded)

/-- Build a `Req` from an incoming HTTP request, the API path segments (with the `api`
    prefix already stripped), and the already-read body. -/
def toReq (config : Config) (r : Request Body.Stream) (segments : List String) (body : String) :
    Req :=
  { method := r.line.method
    segments := segments
    query := fun k => r.line.uri.query.get k
    body := body
    header := headerValue r
    client := clientOf config r }

/-- Guess a `Content-Type` from a file name. -/
def contentTypeOf (name : String) : String :=
  if name.endsWith ".html" then "text/html; charset=utf-8"
  else if name.endsWith ".js" || name.endsWith ".mjs" then "text/javascript; charset=utf-8"
  else if name.endsWith ".css" then "text/css; charset=utf-8"
  else if name.endsWith ".json" then "application/json"
  else if name.endsWith ".svg" then "image/svg+xml"
  else if name.endsWith ".png" then "image/png"
  else if name.endsWith ".ico" then "image/x-icon"
  else if name.endsWith ".woff2" then "font/woff2"
  else "application/octet-stream"

/-- The content codings the client said it accepts, lowercased and stripped of `q` weights. -/
def acceptedEncodings (accept : Option String) : List String :=
  (accept.getD "").splitOn "," |>.map fun part =>
    ((part.splitOn ";").headD "").trimAscii.toString.toLower

/-- Pre-compressed sibling files, most-preferred first. The Lean server has no compressor of its
    own, so compression happens at build time (`frontend/scripts/precompress.mjs` writes a `.br`
    and a `.gz` next to every compressible asset) and this just picks one. -/
def encodedVariants : List (String × String) := [(".br", "br"), (".gz", "gzip")]

/-- The best pre-compressed variant of `p` the client accepts, if one was built. -/
def pickEncoded (p : System.FilePath) (accept : Option String) : IO (Option (System.FilePath × String)) := do
  let accepted := acceptedEncodings accept
  for (ext, coding) in encodedVariants do
    if accepted.contains coding then
      let candidate : System.FilePath := ⟨p.toString ++ ext⟩
      if ← candidate.pathExists then
        return some (candidate, coding)
  return none

/-- How long a static file may be cached. Vite content-hashes everything under `assets/`, so those
    names are immutable and can be cached indefinitely; `index.html` (which names them) must be
    revalidated or a deploy would never be picked up. -/
def cacheControlFor (segs : List String) : String :=
  if segs.head? == some "assets" then "public, max-age=31536000, immutable" else "no-cache"

/-- Whether a path names one of the content-hashed build outputs.

    Their names change whenever their contents do, which is what makes both the immutable
    `Cache-Control` above and the in-memory cache below safe: a deploy writes new names, and the
    old entries are simply never asked for again. -/
def isImmutableAsset (segs : List String) : Bool := segs.head? == some "assets"

/-- Bytes of the content-hashed assets, kept after the first request for each.

    Every request for the application's JavaScript used to be a read of the file off disk, for
    files whose contents cannot change under a name that stays the same. The bound on this is the
    build output, which is a few hundred kilobytes; `index.html` is deliberately not in it, because
    that name *does* get new contents on a deploy. -/
initialize assetCache : IO.Ref (Std.HashMap String ByteArray) ← IO.mkRef {}

/-- Read `p`, going through `assetCache` when the file is one of the immutable build outputs. -/
def readStatic (p : System.FilePath) (cacheable : Bool) : IO ByteArray := do
  let key := p.toString
  if cacheable then
    if let some hit := (← assetCache.get)[key]? then
      return hit
  let content ← IO.FS.readBinFile p
  if cacheable then
    assetCache.modify (·.insert key content)
  return content

/-- A validator for a static file, from what a `stat` already tells us: its size and the time it
    was last written.

    Derived from the metadata rather than from a hash of the contents so that a revalidation can be
    answered without reading the file at all — which is the point of answering one. It identifies
    the exact representation, the `.br` or `.gz` sibling included, since each has its own size and
    mtime and `Vary: Accept-Encoding` is what tells a shared cache they are different things. -/
def fileEtag (md : IO.FS.Metadata) : String :=
  s!"\"{md.byteSize}-{md.modified.sec}.{md.modified.nsec}\""

/-- Whether every path segment names a plain entry inside the frontend directory.

    The segments arrive percent-decoded, so one of them can carry a separator (`%2F`, `%5C`) or a
    NUL that the raw path did not show; joining such a segment would step outside `frontendDir`.
    Dot segments and hidden names are refused as well — the build output contains neither. -/
def staticSegmentsSafe (segs : List String) : Bool :=
  segs.all fun s =>
    !s.isEmpty && !s.startsWith "." && !s.any (fun c => c == '/' || c == '\\' || c == '\x00')

/-- Serve a static file from the configured frontend directory, falling back to `index.html`
    for client-side routes (SPA). Rejects path-traversal attempts.

    Every response carries an `ETag`, including `index.html` — which is `no-cache`, so a browser
    revalidates it on every single load, and without a validator the server had no way to answer
    that with anything but the whole file again. -/
def serveStatic (ctx : AppContext) (segs : List String) (acceptEncoding : Option String)
    (ifNoneMatch : Option String) : Async (Response Body.Full) := do
  if !staticSegmentsSafe segs then
    return ← Response.notFound.text "not found"
  let rel := if segs.isEmpty then "index.html" else "/".intercalate segs
  let serveFile (p : System.FilePath) (ct : String) (cacheControl : String) (cacheable : Bool) :
      Async (Response Body.Full) := do
    -- The bytes actually sent may be a pre-compressed sibling, and it is that file's validator and
    -- length the client is being given.
    let encoded ← (pickEncoded p acceptEncoding : IO (Option (System.FilePath × String)))
    let servedPath := (encoded.map Prod.fst).getD p
    let coding := encoded.map Prod.snd
    let tag := fileEtag (← (servedPath.metadata : IO IO.FS.Metadata))
    -- `Vary` goes on every response, compressed or not, so a shared cache never hands a
    -- `Content-Encoding: br` body to a client that didn't ask for one.
    let base := Response.ok
      |>.header! "Content-Type" ct
      |>.header! "Cache-Control" cacheControl
      |>.header! "Vary" "Accept-Encoding"
      |>.header! "ETag" tag
    let withCoding := match coding with
      | some c => base.header! "Content-Encoding" c
      | none => base
    if ifNoneMatch == some tag then
      (Response.withStatus .notModified
        |>.header! "Cache-Control" cacheControl
        |>.header! "Vary" "Accept-Encoding"
        |>.header! "ETag" tag).fromBytes ByteArray.empty
    else
      withCoding.fromBytes (← (readStatic servedPath cacheable : IO ByteArray))
  let path := ctx.config.frontendDir / rel
  if (← (path.pathExists : IO Bool)) && !(← (path.isDir : IO Bool)) then
    serveFile path (contentTypeOf rel) (cacheControlFor segs) (isImmutableAsset segs)
  else
    let index := ctx.config.frontendDir / "index.html"
    if ← (index.pathExists : IO Bool) then
      serveFile index "text/html; charset=utf-8" "no-cache" false
    else
      Response.notFound.text s!"frontend not built (expected assets in {ctx.config.frontendDir})"

/-- Headers every response carries, API and static files alike: content is never reinterpreted
    as a type other than the one it is labelled with, and a page's address is not sent along to
    other sites it links to. -/
def securityHeaders : List (String × String) :=
  [("X-Content-Type-Options", "nosniff"), ("Referrer-Policy", "same-origin")]

/-- `r` with `securityHeaders` added. -/
def withSecurityHeaders (r : Response α) : Response α :=
  let headers := securityHeaders.foldl (init := r.line.headers) fun hs (k, v) =>
    hs.insert (Header.Name.ofString! k) (Header.Value.ofString! v)
  { r with line := { r.line with headers } }

/-- Answer one request: the API, the API reference, or a file of the built frontend. -/
def handleRequest (h : AppHandler) (req : Request Body.Stream) : ContextAsync (Response Body.Full) := do
    if h.ctx.config.verbose then
      let path := "/" ++ "/".intercalate (req.line.uri.path.toDecodedSegments.filter (· ≠ "")).toList
      IO.eprintln s!"[taxis] {req.line.method} {path}"
    if req.line.method == .options then
      return ← buildResponse { status := .noContent, body := Json.mkObj [] }
    let segs := (req.line.uri.path.toDecodedSegments.filter (· ≠ "")).toList
    -- Dispatch to the API for `/api/*`, and also for the browser-facing OAuth routes at the top
    -- level (`/auth/...`, which Google/GitHub redirect to per the registered redirect URI) and
    -- the MCP endpoint (`/mcp`, kept top-level so it's a short, memorable URL for MCP clients).
    let apiSegs? : Option (List String) := match segs with
      | "api" :: rest => some rest
      | "auth" :: _ => some segs
      | "mcp" :: _ => some segs
      | _ => none
    match apiSegs? with
    | some apiSegs =>
      let body ← req.body.readAll (maximumSize := some (8 * 1024 * 1024 : UInt64))
      let apiResp ← (runApi h.ctx (toReq h.ctx.config req apiSegs body) : IO ApiResponse)
      -- Successful reads get an `ETag` over their serialised body, so a client that already holds
      -- that exact payload can revalidate into a bodyless `304`. The issue list is re-fetched on
      -- almost every navigation, and is by far the largest thing the API returns.
      if req.line.method == .get && apiResp.status == .ok then
        let payload := apiResp.body.compress
        -- The validator identifies the resource, so it is taken over the JSON itself rather than
        -- over whichever encoding this particular client gets. `Vary: Accept-Encoding` on the
        -- response is what keeps that honest for a shared cache.
        let tag := etagOf payload
        if headerValue req "If-None-Match" == some tag then
          notModifiedResponse tag
        else
          let acceptsGzip :=
            (acceptedEncodings (headerValue req "Accept-Encoding")).contains "gzip"
          buildResponseWith
            { apiResp with headers := apiResp.headers ++ #[("ETag", tag), ("Cache-Control", apiCacheControl)] }
            payload acceptsGzip
      else buildResponse apiResp
    | none =>
      match segs with
      -- The API reference describes the API rather than carrying anything out of the tracker, but
      -- a private instance has no reason to be handing its shape to anonymous readers either. It
      -- is served outside `dispatch`, so the check the API routes get has to be made here — which
      -- means resolving the actor, something this branch otherwise never needs to do.
      --
      -- The built frontend below stays public whatever the mode: the sign-in screen is one of
      -- those files, and there is no signing in to an instance that will not serve it.
      | ["docs"] =>
        let actor ← (do
          if !h.ctx.config.privateMode then pure none
          else pure (← resolveActor h.ctx (toReq h.ctx.config req [] "")).actor : IO (Option Actor))
        if h.ctx.mayRead actor then Response.ok.html OpenApi.docsHtml
        -- The same two answers the API routes give, for the same reason: `401` means signing in
        -- would help and `403` means it would not.
        else if actor.isNone then (Response.withStatus .unauthorized).text "authentication required"
        else (Response.withStatus .forbidden).text "your account does not have access to this instance"
      | _ => serveStatic h.ctx segs (headerValue req "Accept-Encoding") (headerValue req "If-None-Match")

instance : Handler AppHandler where
  ResponseBody := Body.Full
  onRequest h req := withSecurityHeaders <$> handleRequest h req
  onFailure _ err := do
    IO.eprintln s!"[issues] connection error: {err}"

/-- Background loop that re-evaluates every check on a fixed interval. -/
partial def sweeperLoop (ctx : AppContext) : Async Unit := do
  let ms : Std.Time.Millisecond.Offset := ⟨Int.ofNat (ctx.config.checkIntervalSeconds * 1000)⟩
  Std.Async.sleep ms
  let n ← (sweepChecks ctx : IO Nat)
  IO.eprintln s!"[issues] check sweep evaluated {n} check(s)"
  sweeperLoop ctx

/-- How often expired sessions are removed, in seconds. -/
def maintenanceIntervalSeconds : Nat := 3600

/-- Housekeeping that runs whatever else is configured: remove the sessions that have expired, so
    the table holds the live ones rather than every sign-in there ever was. -/
def runMaintenance (ctx : AppContext) : IO Unit := do
  try ctx.withDb Db.pruneSessions
  catch e => IO.eprintln s!"[issues] removing expired sessions failed: {e}"

/-- Background loop running `runMaintenance` at start and then every `maintenanceIntervalSeconds`. -/
partial def maintenanceLoop (ctx : AppContext) : Async Unit := do
  (runMaintenance ctx : IO Unit)
  Std.Async.sleep ⟨Int.ofNat (maintenanceIntervalSeconds * 1000)⟩
  maintenanceLoop ctx

/-- Start the HTTP server bound to the configured port on localhost, plus the session maintenance
    loop, and the check sweeper if `checkIntervalSeconds > 0`. -/
def serve (ctx : AppContext) : Async Server := do
  let ipv4 := IPv4Addr.ofString ctx.config.host |>.getD (IPv4Addr.ofParts 127 0 0 1)
  let addr : SocketAddress := .v4 { addr := ipv4, port := ctx.config.port }
  -- Raise the per-request header limits well above the library defaults (maxHeaders := 50).
  -- Behind an HTTP/2-terminating reverse proxy, the browser's single `Cookie` header can be
  -- split into one `Cookie:` line per cookie when downgraded to HTTP/1.1 for the backend
  -- (RFC 9113 §8.2.3), so a client holding many cookies can send well over 50 header fields
  -- and trip `tooManyHeaders`.
  let httpConfig : Std.Http.Config := { maxHeaders := 256, maxHeaderBytes := 256 * 1024 }
  let server ← Std.Http.Server.serve addr (AppHandler.mk ctx) httpConfig
  background (maintenanceLoop ctx)
  if ctx.config.checkIntervalSeconds > 0 then
    background (sweeperLoop ctx)
  return server

end Taxis.Server
