import Taxis.Plugins.Registry
import Taxis.Http.Guard
import Taxis.Config

/-!
# JSON endpoint check plugin

Built-in check kind `json-endpoint`: fetch a `.json` document from a configurable URL, navigate to
a value by a dot-path, and evaluate a configurable comparison against it. The check detail, which
the frontend renders, reports the response's status, content type, size and the time taken, and
whether the comparison held — never anything of the response body, the value found included.

The URL is fetched with `Http.guardedRequest`: only addresses on the public internet are connected
to, on every redirect too, unless the host or address is listed in `checks.allowInternal`.

Config fields:
* `url` — the URL to `GET` (required); the response must be JSON.
* `path` — a dot-path into the response, e.g. `data.status` or `items.0.name` (empty ⇒ the root).
* `op` — one of `eq`, `ne`, `lt`, `le`, `gt`, `ge`, `contains`, `exists`, `truthy`.
* `value` — the value to compare against (ignored by `exists`/`truthy`).
* `authValue` — an optional authentication credential sent as a request header, so the check can
  reach a protected endpoint (e.g. `Bearer <token>`). A secret field: never returned by the API.
  A request carrying it does not follow redirects.
* `authHeader` — the header name to send `authValue` under (defaults to `Authorization`). Headers
  that describe the connection or the request's framing (`Host`, `Connection`, `Content-Length`,
  `Transfer-Encoding`, `Proxy-*`, …) are refused.
-/

open Lean

namespace Taxis.Plugins

/-- Whether `name` may be sent as the authentication header: not one that names the host or
    describes the connection or the framing of the request. -/
def authHeaderAllowed (name : String) : Bool :=
  let n := name.toLower
  !(["host", "connection", "content-length", "transfer-encoding", "te", "trailer", "upgrade",
      "expect", "keep-alive", "forwarded", "x-forwarded-host", "x-forwarded-for"].contains n
    || n.startsWith "proxy-" || n.startsWith ":")

/-- Follow one path segment: an object key, or an array index when the current node is an array. -/
private def navigate (j : Json) (seg : String) : Option Json :=
  match j with
  | .obj _ => (j.getObjVal? seg).toOption
  | .arr a => seg.toNat?.bind (fun i => a[i]?)
  | _ => none

/-- Navigate a dot-path (e.g. `data.items.0.name`) into a JSON value. Empty path ⇒ the root. -/
private def getPath (j : Json) (path : String) : Option Json := Id.run do
  let path := path.trimAscii.toString
  if path.isEmpty then return some j
  let mut cur := j
  for seg in path.splitOn "." do
    match navigate cur seg with
    | some v => cur := v
    | none => return none
  return some cur

/-- Render a JSON scalar as a plain string: the raw contents of a string, else the compact form
    (`42`, `true`, `null`, …). -/
private def asStr (j : Json) : String :=
  (j.getStr?).toOption.getD j.compress

/-- Whether `needle` occurs in `hay` as a substring. -/
private def substr (hay needle : String) : Bool :=
  needle.isEmpty || (hay.splitOn needle).length > 1

/-- The set of operators whose result is a boolean pass/fail. `path` has already been resolved to
    `actual`; `expected` is the configured comparison value. -/
private def applyOp (op actual expected : String) : Except String Bool :=
  let cmp? : Option Ordering := do pure (compare (← actual.toInt?) (← expected.toInt?))
  match op with
  | "eq" => .ok (actual == expected)
  | "ne" => .ok (actual != expected)
  | "contains" => .ok (substr actual expected)
  | "exists" => .ok true
  | "truthy" => .ok (actual != "" && actual != "false" && actual != "0" && actual != "null")
  | "lt" | "le" | "gt" | "ge" =>
    match cmp? with
    | none => .error s!"'{op}' needs integer operands"
    | some o => .ok (match op with
      | "lt" => o == .lt
      | "le" => o != .gt
      | "gt" => o == .gt
      | _    => o != .lt)
  | other => .error s!"unknown operator '{other}'"

private def validate (config : Json) : Except String Unit := do
  let _ ← config.getObjValAs? String "url"
  pure ()

/-- What the detail says about a response: its status, content type (the media type alone, in the
    characters one is written with), size and how long it took. -/
private def describe (resp : Http.Response) (ms : Nat) : String :=
  let mediaType := (resp.header? "content-type").map fun c =>
    let t := ((c.splitOn ";").headD "").trimAscii.toString.toLower
    (String.ofList (t.toList.filter fun ch => ch.isAlphanum || "/.+-_".contains ch)).take 80 |>.toString
  let mediaType := (mediaType.filter (!·.isEmpty)).getD "no content type"
  s!"HTTP {resp.status} · {mediaType} · {resp.body.utf8ByteSize} bytes · {ms} ms"

/-- Fetch `url` and evaluate `op` against the value at `path` of the response. -/
private def fetchAndCompare (url : String) (headers : Array (String × String)) (path op expected : String)
    (limits : Http.Limits := Http.Limits.userUrl) (allow : Array Http.AllowEntry := #[]) :
    IO (CheckStatus × Option String) := do
  let start ← IO.monoMsNow
  match ← Http.guardedRequest "GET" url headers limits allow (readHeaders := #["content-type"]) with
  | .error e => return (.error, some s!"fetch failed: {e}")
  | .ok resp =>
    let info := describe resp ((← IO.monoMsNow) - start)
    if resp.status < 200 || resp.status >= 300 then
      let note := if limits.noRedirects && resp.status / 100 == 3 then
          " (redirects are not followed for a request that carries a credential)" else ""
      return (.error, some s!"fetch failed: {info}{note}")
    let .ok j := Json.parse resp.body | return (.error, some s!"{info} — response is not JSON")
    let loc := if path.trimAscii.isEmpty then "root" else s!"path '{path}'"
    match getPath j path with
    | none =>
      if op == "exists" then return (.failing, some s!"{info} — {loc} not present")
      else return (.error, some s!"{info} — {loc} not present in response")
    | some v =>
      let cond := if op == "exists" || op == "truthy" then op else s!"{op} {expected}"
      match applyOp op (asStr v) expected with
      | .error e => return (.error, some s!"{info} — {e}")
      | .ok true => return (.passing, some s!"{info} — {loc}: {cond} ✓")
      | .ok false => return (.failing, some s!"{info} — {loc}: expected {cond}")

/-- Evaluate the `json-endpoint` check. -/
def jsonEndpointEvaluate (_db : Db.Conn) (config : Json) (_issue : Issue) (_artifacts : Array Artifact) :
    IO (CheckStatus × Option String) := do
  let get (f : String) := (config.getObjValAs? String f).toOption
  let some url := get "url" | return (.error, some "config missing 'url'")
  let path := (get "path").getD ""
  let op := ((get "op").getD "exists").trimAscii.toString
  let expected := (get "value").getD ""
  -- Optional authentication: send `authValue` under `authHeader` (default `Authorization`), so the
  -- check can reach a protected endpoint.
  let baseHeaders := #[("Accept", "application/json"), ("User-Agent", "issues-tracker")]
  let headers : Array (String × String) := match (get "authValue").map (·.trimAscii.toString) with
    | some v => if v.isEmpty then baseHeaders else
        let name := match (get "authHeader").map (·.trimAscii.toString) with
          | some h => if h.isEmpty then "Authorization" else h
          | none => "Authorization"
        baseHeaders.push (name, v)
    | none => baseHeaders
  if !headers.all (authHeaderAllowed ·.1) then return (.error, some "auth header name not allowed")
  -- The credential is a secret field (never returned by the API), so it does not appear in the
  -- detail either — an endpoint that echoes its request headers would otherwise put it there.
  let hide (d : Option String) : Option String :=
    match (get "authValue").map (·.trimAscii.toString) with
    | some v => if v.isEmpty then d else d.map (·.replace v "[credential]")
    | none => d
  -- A request carrying the credential follows no redirect, so the credential only ever goes to
  -- the URL it was configured for.
  let limits := { Http.Limits.userUrl with noRedirects := headers.size > baseHeaders.size }
  let (status, detail) ←
    fetchAndCompare url headers path op expected limits (← currentConfig).checksAllowInternal
  return (status, hide detail)

/-- Check: assert a condition on a value fetched from a JSON URL. -/
def jsonEndpointHandler : CheckHandler where
  kind := "json-endpoint"
  fields := #[
    { name := "url", label := "JSON URL", required := true,
      placeholder := some "https://example.com/status.json" },
    { name := "path", label := "Path", placeholder := some "data.status",
      help := some "Dot-path into the JSON, e.g. items.0.name (blank = whole document)" },
    { name := "op", label := "Operator", placeholder := some "eq",
      help := some "eq, ne, lt, le, gt, ge, contains, exists, truthy" },
    { name := "value", label := "Expected value", placeholder := some "ok",
      help := some "Compared against the value at the path (ignored by exists/truthy)" },
    { name := "authValue", label := "Auth credential", placeholder := some "Bearer <token>",
      help := some "Optional; sent as a request header so the check can reach a protected endpoint. \
        Must be entered again when the URL or the header name changes",
      secret := true, boundTo := #["url", "authHeader"] },
    { name := "authHeader", label := "Auth header name", placeholder := some "Authorization",
      help := some "Header the credential is sent under (defaults to Authorization)" }]
  validateConfig := validate
  evaluate := jsonEndpointEvaluate

initialize registerCheckHandler jsonEndpointHandler

end Taxis.Plugins
