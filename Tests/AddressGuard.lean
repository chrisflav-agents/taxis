import Tests.Hardening

/-!
# Check requests reach public addresses only

`json-endpoint` checks connect only to globally routable addresses unless `checks.allowInternal`
lists the host or the address, on every redirect too, and their detail carries nothing of the
response body. `addressGuardChecks` is run by the test executable's `main`.
-/

open Lean Taxis Taxis.Db Taxis.Server

namespace Taxis.Tests

/-- A local server answering every request with `body` under `status` and `contentType`, counting
    the requests it answers. -/
structure FixedServer where
  status : Std.Http.Status := .ok
  body : String
  contentType : String := "application/json; charset=utf-8"
  served : IO.Ref Nat

instance : Std.Http.Server.Handler FixedServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest h _ := fun _ => do
    h.served.modify (· + 1)
    (Std.Http.Response.withStatus h.status |>.header! "Content-Type" h.contentType).stream fun s =>
      s.send (Std.Http.Chunk.ofByteArray h.body.toUTF8)

/-- Addresses no check may reach unless allowed, one or more per refused range. -/
private def refusedAddrs : List String :=
  ["127.0.0.1", "127.255.255.254", "10.0.0.1", "10.255.255.255", "172.16.0.1", "172.31.255.254",
   "192.168.0.1", "192.168.255.255", "169.254.0.1", "169.254.169.254", "100.64.0.1",
   "100.127.255.254", "0.0.0.0", "0.1.2.3", "255.255.255.255", "198.18.0.1", "198.19.255.254",
   "192.0.2.1", "224.0.0.1", "240.0.0.1",
   "::", "::1", "fe80::1", "febf::1", "fc00::1", "fd12:3456::1", "ff02::1", "2001:db8::1",
   "::ffff:127.0.0.1", "::ffff:7f00:2", "::ffff:10.0.0.1", "::ffff:172.16.0.1",
   "::ffff:192.168.1.1", "::ffff:169.254.169.254", "::ffff:100.64.0.1", "::ffff:0.0.0.0",
   "::ffff:255.255.255.255", "::127.0.0.1", "64:ff9b::a00:1",
   -- one per remaining range
   "2002:7f00:1::1", "2001::1", "2001:1::1", "fec0::1", "feff::1", "100::1", "64:ff9b:1::1",
   "::ffff:0:8.8.8.8", "::ffff:0:7f00:1", "192.0.0.1", "192.88.99.1", "198.51.100.7",
   "203.0.113.9"]

/-- Odd spellings of 127.0.0.1 that `curl` reads as an address, and the ones that are not. -/
private def oddLoopbacks : List String := ["2130706433", "0x7f.1", "127.1", "0x7f000001", "0177.0.0.1"]

/-- Addresses on the public internet. -/
private def globalAddrs : List String :=
  ["8.8.8.8", "1.1.1.1", "172.32.0.1", "100.128.0.1", "198.20.0.1", "169.255.0.1",
   "2606:4700:4700::1111", "2a00:1450::1", "::ffff:8.8.8.8"]

/-- Evaluate a `json-endpoint` check with `checks.allowInternal` set to `allow`. -/
private def evalWith (ctx : AppContext) (allow : Array Http.AllowEntry) (config : Json) :
    IO (CheckStatus × String) := do
  let before ← currentConfig
  setCurrentConfig { before with checksAllowInternal := allow }
  let issue ← ctx.withDb (createIssue · { title := "address check" })
  let (status, detail) ← ctx.withRead (Plugins.jsonEndpointEvaluate · config issue #[])
  setCurrentConfig before
  pure (status, detail.getD "")

/-- A check config fetching `url`, asserting `op` on `path`. -/
private def cfg (url : String) (path := "ok") (op := "truthy") (value := "") : Json :=
  Json.mkObj [("url", Json.str url), ("path", Json.str path), ("op", Json.str op),
    ("value", Json.str value)]

/-- The port of a `serveLocal` base URL. -/
private def portOf (base : String) : String := (base.splitOn ":").getLastD ""

def addressGuardChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "address-guard"
  let served ← IO.mkRef 0
  let (http, base) ← serveLocal ({ body := "{\"ok\":true}", served } : FixedServer)
  let port := portOf base
  let refused (r : CheckStatus × String) := r.1 == .error && r.2 == "fetch failed: address not allowed"
  -- Without an allowlist, no internal address is connected to, however it is written.
  let viaV4 ← evalWith ctx #[] (cfg s!"http://127.0.0.1:{port}/s.json")
  let viaV6 ← evalWith ctx #[] (cfg s!"http://[::1]:{port}/s.json")
  let viaMapped ← evalWith ctx #[] (cfg s!"http://[::ffff:127.0.0.1]:{port}/s.json")
  let viaName ← evalWith ctx #[] (cfg s!"http://localhost:{port}/s.json")
  let viaUserinfo ← evalWith ctx #[] (cfg s!"http://example.com@127.0.0.1:{port}/s.json")
  let viaMetadata ← evalWith ctx #[] (cfg "http://169.254.169.254/latest/meta-data/")
  let servedRefused ← served.get
  -- Listed, they are.
  let loopback := #[Http.AllowEntry.range (Http.IpRange.parse? "127.0.0.0/8").get!]
  let byRange ← evalWith ctx loopback (cfg s!"http://127.0.0.1:{port}/s.json")
  let byHost ← evalWith ctx #[.host "localhost"] (cfg s!"http://LocalHost.:{port}/s.json")
  -- A name resolving to a listed and an unlisted address is refused as a whole.
  let partly ← evalWith ctx loopback (cfg s!"http://localhost:{port}/s.json")
  -- Each redirect is checked: an allowed endpoint redirecting to an internal address that is not
  -- listed is refused; redirecting to a listed one is followed.
  let (redirHttp, redirBase) ← serveLocal ({ target := s!"http://[::1]:{port}/s.json" } : RedirectServer)
  let redirBlocked ← evalWith ctx loopback (cfg s!"{redirBase}/r.json")
  redirHttp.shutdown.block
  let (redirHttp, redirBase) ← serveLocal ({ target := s!"http://10.0.0.1:{port}/s.json" } : RedirectServer)
  let redirPrivate ← evalWith ctx loopback (cfg s!"{redirBase}/r.json")
  redirHttp.shutdown.block
  let (redirHttp, redirBase) ← serveLocal ({ target := s!"{base}/s.json" } : RedirectServer)
  let redirAllowed ← evalWith ctx loopback (cfg s!"{redirBase}/r.json")
  redirHttp.shutdown.block
  -- A redirect loop ends.
  let (loopHttp, loopBase) ← serveLocal ({ target := "/again.json" } : RedirectServer)
  let redirLoop ← evalWith ctx loopback (cfg s!"{loopBase}/r.json")
  loopHttp.shutdown.block
  http.shutdown.block
  -- Nothing of the response body reaches the detail: not the value at the path, not a body that is
  -- not JSON, not the body of an error answer.
  let secret := "body-content-7f3a"
  let servedB ← IO.mkRef 0
  let (bodyHttp, bodyBase) ← serveLocal
    ({ body := s!"\{\"v\":\"{secret}\",\"n\":\"{secret}\",\"nested\":\{\"x\":\"{secret}\"}}",
       served := servedB } : FixedServer)
  let bodyUrl := s!"{bodyBase}/s.json"
  let bodyRuns ← [cfg bodyUrl "v" "truthy", cfg bodyUrl "v" "eq" "other", cfg bodyUrl "v" "ne" "other",
    cfg bodyUrl "v" "contains" "7f3a", cfg bodyUrl "n" "lt" "5", cfg bodyUrl "nested" "eq" "x",
    cfg bodyUrl "" "exists", cfg bodyUrl "missing" "eq" "x"].mapM (evalWith ctx loopback)
  bodyHttp.shutdown.block
  let (textHttp, textBase) ← serveLocal
    ({ body := s!"plain {secret}", contentType := "text/plain", served := servedB } : FixedServer)
  let textRun ← evalWith ctx loopback (cfg s!"{textBase}/s.json")
  textHttp.shutdown.block
  let (errHttp, errBase) ← serveLocal
    ({ status := .internalServerError, body := s!"\{\"error\":\"{secret}\"}", served := servedB } : FixedServer)
  let errRun ← evalWith ctx loopback (cfg s!"{errBase}/s.json")
  errHttp.shutdown.block
  let (ctHttp, ctBase) ← serveLocal
    ({ body := "{\"ok\":true}", contentType := s!"application/json; x={secret}", served := servedB } : FixedServer)
  let ctRun ← evalWith ctx loopback (cfg s!"{ctBase}/s.json")
  ctHttp.shutdown.block
  let clean (r : CheckStatus × String) := !mentions r.2 secret && !mentions r.2 "7f3a\""
  let described (r : CheckStatus × String) :=
    r.2.startsWith "HTTP 200 · application/json · " && mentions r.2 " bytes · " && mentions r.2 " ms"
  let hostOf (u : String) := (Http.urlHost? u).map (·.2)
  let curl := Http.curlConfig "GET" "https://x.test" (limits :=
    { connectTo := (Http.parseIp? "93.184.216.34"), noProxy := true })
  pure [
    ("check addresses: the range list parses whole", Http.nonGlobalRanges.size == 28),
    ("check addresses: curl is pinned and bypasses proxies",
      mentions curl "connect-to = \"::93.184.216.34:\"" && mentions curl "noproxy = \"*\""
        && !mentions (Http.curlConfig "GET" "https://x.test") "connect-to"
        && !mentions (Http.curlConfig "GET" "https://x.test") "noproxy"),
    ("check addresses: odd IPv4 notations are not hosts that pass as public",
      oddLoopbacks.all fun h => match Http.parseIp? h with
        | some a => !Http.isGlobalAddr a
        | none => true),
    ("check addresses: a backslash, escape or space in the authority is refused",
      (Http.urlHost? "http://a\\@b/").isNone && (Http.urlHost? "http://a%40b/").isNone
        && (Http.urlHost? "http://a b/").isNone && (Http.urlHost? "http://[fe80::1%25eth0]/").isNone
        && hostOf "http://user@example.com:8080/p" == some "example.com"),
    ("check credentials: connection-level header names are refused",
      ["Host", "host", "Transfer-Encoding", "Content-Length", "Proxy-Authorization", "Connection"].all
        (!Plugins.authHeaderAllowed ·) && Plugins.authHeaderAllowed "X-Api-Key"
        && Plugins.authHeaderAllowed "Authorization"),
    ("check addresses: every refused range is refused",
      refusedAddrs.all fun a => (Http.parseIp? a).any (!Http.isGlobalAddr ·)),
    ("check addresses: public addresses are not",
      globalAddrs.all fun a => (Http.parseIp? a).any Http.isGlobalAddr),
    ("check addresses: an IPv4 loopback URL is refused", refused viaV4),
    ("check addresses: an IPv6 loopback URL is refused", refused viaV6),
    ("check addresses: an IPv4-mapped IPv6 URL is refused", refused viaMapped),
    ("check addresses: a host name resolving to loopback is refused", refused viaName),
    ("check addresses: user information in the URL changes nothing", refused viaUserinfo),
    ("check addresses: the metadata address is refused", refused viaMetadata),
    ("check addresses: nothing refused was connected to", servedRefused == 0),
    ("check addresses: an allowed range is fetched", byRange.1 == .passing),
    ("check addresses: an allowed host is fetched", byHost.1 == .passing),
    ("check addresses: a host with an unlisted address is refused", refused partly),
    ("check addresses: a redirect to a refused IPv6 address is refused", refused redirBlocked),
    ("check addresses: a redirect to a private address is refused", refused redirPrivate),
    ("check addresses: a redirect to an allowed address is followed", redirAllowed.1 == .passing),
    ("check addresses: a redirect loop ends",
      redirLoop.1 == .error && redirLoop.2 == "fetch failed: too many redirects"),
    ("check addresses: allowlist entries parse",
      Http.AllowEntry.parse? "Status.Internal." == some (.host "status.internal")
        && Http.AllowEntry.parse? "10.0.0.0/8" == (Http.IpRange.parse? "10.0.0.0/8").map .range
        && Http.AllowEntry.parse? "fd00::/8" == (Http.IpRange.parse? "fd00::/8").map .range
        && Http.AllowEntry.parse? "10.0.0.0/33" == none && Http.AllowEntry.parse? " " == none),
    ("check detail: no body content, whatever the operator",
      bodyRuns.all clean && bodyRuns.all described),
    ("check detail: the outcomes are still reported",
      bodyRuns.map (·.1) == [.passing, .failing, .passing, .passing, .error, .failing, .passing, .error]),
    ("check detail: a body that is not JSON is not shown",
      textRun.1 == .error && clean textRun && mentions textRun.2 "text/plain"),
    ("check detail: an error answer's body is not shown",
      errRun.1 == .error && clean errRun && textRun.2.length > 0 && errRun.2.startsWith "fetch failed: HTTP 500"),
    ("check detail: the content type is reported without its parameters",
      ctRun.1 == .passing && clean ctRun && described ctRun)]

end Taxis.Tests
