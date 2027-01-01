import Std.Async.DNS
import Taxis.Http.Client
import Taxis.Http.ClientAddr

/-!
# Requests to addresses on the public internet only

A check's endpoint is a URL a user typed, fetched by the server from wherever the server runs — a
place that can usually reach addresses the user cannot: the machine itself, the network it is on,
a cloud provider's metadata service. `guardedRequest` only connects to addresses that are globally
routable, unless the operator listed the host or the address in `checks.allowInternal`.

The host is resolved here, every address it resolves to is checked, and `curl` is then told to
connect to the checked address (`connect-to`) rather than resolving the name again, so a name
cannot answer one address to the check and another to the connection. Redirects are followed here
rather than by `curl`, one hop at a time, so each hop is checked the same way. The request goes
straight to the address — not through `HTTP_PROXY`/`HTTPS_PROXY`, which would resolve the name
again on its own, and `curl` is run with `-q`, so no `~/.curlrc` changes that.

NAT64 (`64:ff9b::/96`), which carries an IPv4 address in an IPv6 one, is refused along with the
other ranges that are not globally routable.

Addresses are pure values, so which ones are refused is testable without a network.
-/

open Std.Net

namespace Taxis.Http

/-- Address ranges that are not globally routable: this host, private and shared networks,
    link-local, documentation and benchmarking ranges, multicast and reserved space. IPv4 addresses
    mapped into IPv6 (`::ffff:a.b.c.d`) are checked as the IPv4 address they carry (`ipBits`). -/
def nonGlobalRanges : Array IpRange :=
  #["0.0.0.0/8", "10.0.0.0/8", "100.64.0.0/10", "127.0.0.0/8", "169.254.0.0/16", "172.16.0.0/12",
    "192.0.0.0/24", "192.0.2.0/24", "192.88.99.0/24", "192.168.0.0/16", "198.18.0.0/15",
    "198.51.100.0/24", "203.0.113.0/24", "224.0.0.0/4", "240.0.0.0/4",
    -- IPv6: unspecified and loopback, IPv4-compatible, IPv4-translated (SIIT), NAT64, discard, IETF protocol assignments
    -- (Teredo among them), documentation, 6to4, unique local, link-local, site-local, multicast.
    "::/96", "::1/128", "::ffff:0:0:0/96", "64:ff9b::/96", "64:ff9b:1::/48", "100::/64", "2001::/23", "2001:db8::/32",
    "2002::/16", "fc00::/7", "fe80::/10", "fec0::/10", "ff00::/8"].map (IpRange.parse? · |>.get!)

/-- Whether `a` is a globally routable address. -/
def isGlobalAddr (a : IPAddr) : Bool :=
  !nonGlobalRanges.any (·.contains a)

/-- An entry of `checks.allowInternal`: a host name, or an address or range. -/
inductive AllowEntry where
  | host (name : String)
  | range (r : IpRange)
deriving Inhabited, DecidableEq

/-- Read an allowlist entry: an address or range (`10.0.0.5`, `10.1.0.0/16`, `fd00::/8`), or else
    a host name, compared ignoring case and a trailing dot. -/
def AllowEntry.parse? (s : String) : Option AllowEntry :=
  let s := s.trimAscii.toString
  if s.isEmpty then none else
  match IpRange.parse? s with
  | some r => some (.range r)
  | none =>
    if s.any (fun c => c == '/' || c == ':' || c == '@' || c == ' ') then none
    else some (.host (s.toLower.dropEndWhile (· == '.')).toString)

instance : ToString AllowEntry where
  toString
    | .host n => n
    | .range r => toString r

/-- The scheme (lower case) and host of an `http`/`https` URL: the host without brackets, user
    information, port or trailing dot, in lower case. -/
def urlHost? (url : String) : Option (String × String) := do
  let scheme :: rest := url.trimAscii.toString.splitOn "://" | none
  if rest.isEmpty then none
  let rest := "://".intercalate rest
  let scheme := scheme.toLower
  if scheme != "http" && scheme != "https" then none
  let authority := rest.takeWhile (fun c => c != '/' && c != '?' && c != '#') |>.toString
  -- What `curl` might read differently (a backslash ends its host, a `%` escapes) is refused.
  if authority.any (fun c => c == '\\' || c == '%' || c.isWhitespace || c.toNat < 32) then none
  let hostPort := (authority.splitOn "@").getLast!
  let host ←
    if hostPort.startsWith "[" then
      match hostPort.splitOn "]" with
      | h :: _ => some (h.drop 1).toString
      | [] => none
    else (hostPort.splitOn ":").head?
  let host := (host.toLower.dropEndWhile (· == '.')).toString
  if host.isEmpty then none
  pure (scheme, host)

/-- The addresses `host` resolves to: itself when it is an address. -/
def resolveHost (host : String) : IO (Except String (Array IPAddr)) := do
  match parseIp? host with
  | some a => return .ok #[a]
  | none =>
    try
      let addrs ← (Std.Async.DNS.getAddrInfo host "").block
      if addrs.isEmpty then return .error "could not resolve host" else return .ok addrs
    catch _ => return .error "could not resolve host"

/-- The addresses to try for `host`, which resolved to `addrs`, once every one of them is globally
    routable — or allowed, by `host` being listed or the address being in a listed range: each
    once, IPv4 first. A host resolving to any refused address is refused as a whole, rather than
    tried on its remaining addresses. -/
def checkedAddrs (allow : Array AllowEntry) (host : String) (addrs : Array IPAddr) :
    Except String (Array IPAddr) := do
  let hostListed := allow.contains (.host host)
  let allowed (a : IPAddr) := hostListed || isGlobalAddr a ||
    allow.any fun | .range r => r.contains a | .host _ => false
  if !addrs.all allowed then throw "address not allowed"
  let distinct := addrs.foldl (fun acc a => if acc.contains a then acc else acc.push a) #[]
  let (v4, v6) := distinct.partition fun | .v4 _ => true | .v6 _ => false
  if distinct.isEmpty then throw "could not resolve host"
  pure (v4 ++ v6)

/-- The message for a failed `curl` run: fixed, so nothing of what the far end said comes back. -/
private def fetchError (e : String) : String :=
  if e.startsWith "response larger than" then "response too large"
  else if e.startsWith "curl exited 28" then "timed out"
  else "could not connect"

/-- How many redirects `guardedRequest` follows. -/
def maxGuardedRedirects : Nat := 5

/-- `request`, to globally routable addresses only (or ones `allow` lists), on every redirect too:
    see the module documentation. Redirects are followed unless `limits.noRedirects`, where a
    `3xx` answer is the response. Errors are short fixed messages. -/
partial def guardedRequest (method url : String) (headers : Array (String × String) := #[])
    (limits : Limits := Limits.userUrl) (allow : Array AllowEntry := #[])
    (readHeaders : Array String := #[]) (hops : Nat := 0) : IO (Except String Response) := do
  let some (scheme, host) := urlHost? url | return .error "unsupported URL"
  if limits.httpsOnly && scheme != "https" then return .error "unsupported URL"
  let addrs ← match ← resolveHost host with
    | .ok addrs => pure addrs
    | .error e => return .error e
  let addrs ← match checkedAddrs allow host addrs with
    | .ok a => pure a
    | .error e => return .error e
  -- Each checked address in turn, for as long as the connection is what fails (`curl` exit 7).
  let mut result : Except String Response := .error "curl exited 7"
  for addr in addrs do
    let once := { limits with noRedirects := true, connectTo := some addr, noProxy := true }
    result ← request method url headers (limits := once) (readHeaders := readHeaders)
    let refused := match result with
      | .error e => e.startsWith "curl exited 7:"
      | .ok _ => false
    if !refused then break
  match result with
  | .error e => return .error (fetchError e)
  | .ok resp =>
    let next := resp.redirectUrl.filter (!·.isEmpty)
    match next with
    | some next =>
      if limits.noRedirects || resp.status < 300 || resp.status ≥ 400 then return .ok resp
      if hops ≥ maxGuardedRedirects then return .error "too many redirects"
      guardedRequest method next headers limits allow readHeaders (hops + 1)
    | none => return .ok resp

end Taxis.Http
