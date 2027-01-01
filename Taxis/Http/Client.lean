import Std.Net.Addr
import Taxis.Json

/-!
# HTTP client

A small outbound HTTP client used by check and import plugins and by the `taxis` command-line
client, implemented by shelling out to `curl`. This keeps the tracker dependency-free on the client
side (the in-core `Std.Http` is a server) while remaining perfectly adequate for the low-volume API
calls plugins make.

Everything about the request — method, URL, headers and body — is handed to `curl` as a config
file on its standard input (`curl -K -`), not as arguments. Arguments are readable by every user
on the machine through `/proc/<pid>/cmdline`, and two of the things a request carries are a bearer
token and a body of arbitrary size, neither of which belongs there (the second also runs into the
kernel's argument-length limit).

Because the transport is `curl`, the standard proxy environment applies unchanged (except to
requests made through `guardedRequest`, which connect straight to a checked address): `HTTPS_PROXY`,
`HTTP_PROXY`, `ALL_PROXY` and `NO_PROXY` (and their lower-case spellings). A custom CA bundle is
taken from `CURL_CA_BUNDLE` or, failing that, `SSL_CERT_FILE` and passed explicitly, so it applies
whichever TLS backend this `curl` was built against — which is what a TLS-intercepting proxy in
front of the server needs.
-/

open Lean

namespace Taxis.Http

/-- An HTTP response: numeric status and raw body, and the values of the response headers the
    request asked to read (`request`'s `readHeaders`) that were present. -/
structure Response where
  status : Nat
  body : String
  headers : Array (String × String) := #[]
  /-- Where a redirect answer points, as an absolute URL: read only when redirects are not
      followed (`Limits.noRedirects`), for a caller that follows them itself. -/
  redirectUrl : Option String := none
deriving Repr

/-- The value of response header `name` (ignoring case), if it was asked for and present. -/
def Response.header? (r : Response) (name : String) : Option String :=
  (r.headers.find? (·.1.toLower == name.toLower)).map (·.2)

/-- Quote a string for a curl config file: double quotes, with backslash escapes for the
    characters curl's config parser interprets (`\\`, `\"`, and the control characters `\n`, `\r`,
    `\t`, `\v`). Everything else, including multi-byte UTF-8, passes through untouched. -/
def curlQuote (s : String) : String := Id.run do
  let mut out := "\""
  for c in s.toList do
    out := match c with
      | '\\' => out ++ "\\\\"
      | '"' => out ++ "\\\""
      | '\n' => out ++ "\\n"
      | '\r' => out ++ "\\r"
      | '\t' => out ++ "\\t"
      | '\x0b' => out ++ "\\v"
      | c => out.push c
  return out.push '"'

/-- Bounds on an outbound request the server makes on its own account (to OpenID providers), where
    the far end is not trusted to be well-behaved. `{}` is no bound at all: what plugins and the
    command-line client use. -/
structure Limits where
  /-- Use `https` only, for the request and for every redirect it follows. -/
  httpsOnly : Bool := false
  /-- Give up after this many seconds. -/
  maxTime : Option Nat := none
  /-- Refuse a response body larger than this many bytes. -/
  maxFilesize : Option Nat := none
  /-- Use `http` or `https` only, for the request and for every redirect it follows: no `file`,
      `gopher`, `dict` or any other scheme `curl` would otherwise accept in a URL it is given. -/
  webOnly : Bool := false
  /-- Do not follow redirects: a `3xx` answer is the response. For a request carrying a
      credential, which must only go to the host it was given for. -/
  noRedirects : Bool := false
  /-- Connect to this address, whatever host the URL names, instead of resolving it: for a caller
      that resolved and checked the address itself (`guardedRequest`). -/
  connectTo : Option Std.Net.IPAddr := none
  /-- Connect directly, ignoring `HTTP_PROXY`/`HTTPS_PROXY`/`ALL_PROXY`. -/
  noProxy : Bool := false

/-- Whether `url` is plain `http` to a loopback host: `localhost`, `127.0.0.1` or `[::1]`, with
    or without a port.

    Read off the URL's authority — everything between `://` and the first `/`, `?` or `#` — rather
    than its first few characters: `http://localhost:1@evil.example/` starts like a loopback URL
    and goes to `evil.example`, as `localhost:1` is its user name and password. An authority with
    user information in it, or anything `curl` might read differently (a backslash, a port that is
    not digits), is not counted as loopback at all. -/
def isLoopbackHttp (url : String) : Bool := Id.run do
  if (url.take 7).toString.toLower != "http://" then return false
  let authority := (url.drop 7).takeWhile (fun c => c != '/' && c != '?' && c != '#') |>.toString
  if authority.any (fun c => c == '@' || c == '\\' || c == '%') then return false
  let (host, port) :=
    if authority.startsWith "[" then
      match authority.splitOn "]" with
      | [h, p] => (h ++ "]", p)
      | _ => ("", "")
    else
      match authority.splitOn ":" with
      | [h] => (h, "")
      | [h, p] => (h, ":" ++ p)
      | _ => ("", "")
  let portOk := port.isEmpty || (port.startsWith ":" && (port.drop 1).all Char.isDigit)
  return portOk && ["localhost", "127.0.0.1", "[::1]"].contains host.toLower

/-- The limits for a request to a URL a user typed in (a check's endpoint): `http` or `https`
    only, and bounded in time and size like `Limits.outbound`, as the far end is whatever the user
    chose. -/
def Limits.userUrl : Limits :=
  { webOnly := true, maxTime := some 10, maxFilesize := some 1048576 }

/-- The limits for requests to OpenID providers. Plain `http` is allowed for the first request
    only to a loopback address (`isLoopbackHttp`) — a provider on the developer's machine, the one
    place configuration and discovery accept an `http` issuer — and never on a redirect. -/
def Limits.outbound (url : String) : Limits :=
  { httpsOnly := !isLoopbackHttp url, maxTime := some 10, maxFilesize := some 1048576 }

/-- The curl config (`curl -K -`) for one request. Pure, so what goes on the wire is testable
    without a network: one `option = "value"` per line.

    `data-raw` rather than `data-binary`: it is the one data option that never reads a value
    starting with `@` as a file name to upload. -/
def curlConfig (method : String) (url : String) (headers : Array (String × String) := #[])
    (body : Option String := none) (caBundle : Option String := none) (limits : Limits := {})
    (readHeaders : Array String := #[]) : String :=
  -- Each header asked for goes on a line of its own before the status code (`%header{…}`, curl
  -- 7.84 and later), empty when the response did not carry it.
  let headerOut := String.join (readHeaders.toList.map fun h => "\n%header{" ++ h ++ "}")
  -- Where a redirect not followed points, on a line of its own after them.
  let headerOut := if limits.noRedirects then headerOut ++ "\n%{redirect_url}" else headerOut
  let lines : Array String := #["silent", "show-error"]
  let lines := if limits.noRedirects then lines else lines.push "location"
  let lines := lines ++ #[
    s!"request = {curlQuote method}",
    s!"write-out = {curlQuote (headerOut ++ "\n%{http_code}")}"]
  let lines := if limits.httpsOnly then lines.push s!"proto = {curlQuote "=https"}"
    else if limits.webOnly then lines.push s!"proto = {curlQuote "=http,https"}"
    else lines
  -- Redirects are followed (`location`) unless `noRedirects`; where any request is bounded, so
  -- are they.
  let bounded := limits.httpsOnly || limits.maxTime.isSome || limits.maxFilesize.isSome
  let lines := if limits.webOnly && !limits.httpsOnly then
      lines.push s!"proto-redir = {curlQuote "=http,https"}"
    else if bounded then lines.push s!"proto-redir = {curlQuote "=https"}"
    else lines
  let lines := match limits.maxTime with
    | some t => lines.push s!"max-time = {curlQuote (toString t)}"
    | none => lines
  let lines := match limits.maxFilesize with
    | some n => lines.push s!"max-filesize = {curlQuote (toString n)}"
    | none => lines
  -- `connect-to` with no host and port to match applies to every connection the request makes;
  -- no port to connect to keeps the URL's.
  let lines := match limits.connectTo with
    | some (.v4 a) => lines.push s!"connect-to = {curlQuote s!"::{a}:"}"
    | some (.v6 a) => lines.push s!"connect-to = {curlQuote s!"::[{a}]:"}"
    | none => lines
  let lines := if limits.noProxy then lines.push s!"noproxy = {curlQuote "*"}" else lines
  let lines := lines ++ headers.map fun (k, v) => s!"header = {curlQuote s!"{k}: {v}"}"
  let lines := match body with
    | some b => lines.push s!"data-raw = {curlQuote b}"
    | none => lines
  let lines := match caBundle with
    | some ca => lines.push s!"cacert = {curlQuote ca}"
    | none => lines
  let lines := lines.push s!"url = {curlQuote url}"
  "\n".intercalate lines.toList ++ "\n"

/-- The CA bundle named by the environment: `CURL_CA_BUNDLE`, else `SSL_CERT_FILE`. Empty values
    count as unset. -/
def caBundleFromEnv : IO (Option String) := do
  let nonEmpty (v : Option String) := v.filter (!·.isEmpty)
  return nonEmpty (← IO.getEnv "CURL_CA_BUNDLE") <|> nonEmpty (← IO.getEnv "SSL_CERT_FILE")

/-- Write `s` to a child's stdin and close it, which is what tells `curl -K -` the config has
    ended. A function of its own so the handle is released (and the pipe closed) when it returns. -/
private def feed (h : IO.FS.Handle) (s : String) : IO Unit := do
  h.putStr s
  h.flush

/-- What `curl` may write besides the body: the newline and status code `write-out` appends. -/
def outputSlack : Nat := 64

/-- Read `h` to its end, or stop once more than `max` bytes have come and return `none`. Read in
    chunks, so a response that never ends is not held in memory past the bound. -/
partial def readBounded (h : IO.FS.Handle) (max : Option Nat) : IO (Option ByteArray) :=
  go .empty
where
  go (acc : ByteArray) : IO (Option ByteArray) := do
    let chunk ← h.read 65536
    if chunk.isEmpty then return some acc
    let acc := acc ++ chunk
    if max.any (acc.size > ·) then return none
    go acc

/-- Perform an HTTP request via `curl`. Headers are `(name, value)` pairs.

    `limits.maxFilesize` is enforced here as well as by `curl`: `max-filesize` only bounds a
    response that announces its length (older `curl`s, such as Debian bookworm's, let a chunked
    one through), so the output is read up to the bound and `curl` stopped past it. -/
def request (method : String) (url : String)
    (headers : Array (String × String) := #[]) (body : Option String := none)
    (limits : Limits := {}) (readHeaders : Array String := #[]) : IO (Except String Response) := do
  let config := curlConfig method url headers body (← caBundleFromEnv) limits readHeaders
  let child ← try
      IO.Process.spawn { cmd := "curl", args := #["-q", "-K", "-"],
                         stdin := .piped, stdout := .piped, stderr := .piped }
    catch e => return .error s!"could not run curl: {e}"
  let (stdin, child) ← child.takeStdin
  feed stdin config
  let stderrTask ← IO.asTask child.stderr.readToEnd Task.Priority.dedicated
  let stdout? ← readBounded child.stdout (limits.maxFilesize.map (· + outputSlack))
  if stdout?.isNone then child.kill
  let stderr ← match ← IO.wait stderrTask with
    | .ok s => pure s
    | .error _ => pure ""
  let exitCode ← child.wait
  let some stdoutBytes := stdout?
    | return .error s!"response larger than {limits.maxFilesize.getD 0} bytes"
  if exitCode != 0 then
    return .error s!"curl exited {exitCode}: {stderr.trimAscii}"
  let some stdout := String.fromUTF8? stdoutBytes
    | return .error "response is not valid UTF-8"
  -- The body is followed by a line per header asked for, and a final line containing the HTTP
  -- status code.
  let parts := stdout.splitOn "\n"
  match parts.getLast? with
  | none => return .error "malformed curl output"
  | some statusStr =>
    let rest := parts.dropLast
    let (rest, redirectUrl) :=
      if limits.noRedirects then (rest.dropLast, rest.getLast?.map (·.trimAscii.toString))
      else (rest, none)
    if rest.length < readHeaders.size then return .error "malformed curl output"
    let bodyStr := "\n".intercalate (rest.take (rest.length - readHeaders.size))
    let values := rest.drop (rest.length - readHeaders.size)
    let respHeaders := (readHeaders.toList.zip values).filterMap fun (h, v) =>
      let v := v.trimAscii.toString
      if v.isEmpty then none else some (h, v)
    match statusStr.trimAscii.toString.toNat? with
    | some status => return .ok { status, body := bodyStr, headers := respHeaders.toArray,
                                  redirectUrl }
    | none => return .error s!"could not parse status: {statusStr}"

/-- The message to show for a failed response: the server's own `{"error": "..."}` when the body
    is one (every taxis error is), and otherwise the body as it came. -/
def errorMessage (body : String) : String :=
  match Json.parse body with
  | .ok j => match j.getObjValAs? String "error" with
    | .ok msg => msg
    | .error _ => body.trimAscii.toString
  | .error _ => body.trimAscii.toString

/-- Perform a request and parse the body as JSON, requiring a 2xx status. A non-2xx answer is
    reported as `HTTP <status>: <message>`. -/
def requestJson (method : String) (url : String)
    (headers : Array (String × String) := #[]) (body : Option String := none)
    (limits : Limits := {}) : IO (Except String Json) := do
  match ← request method url headers body limits with
  | .error e => return .error e
  | .ok resp =>
    if resp.status < 200 || resp.status >= 300 then
      return .error s!"HTTP {resp.status}: {errorMessage resp.body}"
    match Json.parse resp.body with
    | .error e => return .error s!"invalid JSON response: {e}"
    | .ok j => return .ok j

end Taxis.Http
