import Std.Net.Addr

/-!
# Client addresses

Who a request came from, as far as limits on anonymous requests need to know: the address of the
peer the connection came from, or — when that peer is a reverse proxy the operator named in
`trustedProxies` — the address the proxy says it is forwarding for, in `X-Forwarded-For`.

`X-Forwarded-For` is whatever the client put there, with each proxy on the way appending the
address it was connected to from. So it is read from the right: past every hop that is a trusted
proxy, the first address that is not one is the client, and anything to the left of it is the
client's own say-so. Without a trusted proxy configured the header is not read at all — anyone can
send one.

Addresses are pure values here, so the rules are testable without a socket.
-/

open Std.Net

namespace Taxis.Http

/-- An address as a number, with its width in bits: 32 for IPv4, 128 for IPv6. IPv4 addresses
    mapped into IPv6 (`::ffff:a.b.c.d`, what a dual-stack socket reports) count as the IPv4 address
    they carry, so one client is one client whichever way it arrived. -/
def ipBits : IPAddr → Nat × Nat
  | .v4 a => (a.octets.toList.foldl (fun n o => n * 256 + o.toNat) 0, 32)
  | .v6 a =>
    let n := a.segments.toList.foldl (fun n s => n * 65536 + s.toNat) 0
    if n >>> 32 == 0xffff then (n % 2 ^ 32, 32) else (n, 128)

/-- Parse an address as `X-Forwarded-For` or a configuration file writes one: dotted IPv4, or
    IPv6 with or without brackets. -/
def parseIp? (s : String) : Option IPAddr :=
  let s := s.trimAscii.toString
  let s := if s.startsWith "[" && s.endsWith "]" then (s.drop 1).dropEnd 1 |>.toString else s
  match IPv4Addr.ofString s with
  | some a => some (.v4 a)
  | none => (IPv6Addr.ofString s).map .v6

/-- A range of addresses, `addr/prefixLen`: what `trustedProxies` lists. -/
structure IpRange where
  addr : IPAddr
  /-- Leading bits that must match; the full width for a single address. -/
  prefixLen : Nat
deriving Inhabited, DecidableEq

instance : ToString IpRange where
  toString r := s!"{r.addr.toString}/{r.prefixLen}"

/-- Parse `a.b.c.d`, `a.b.c.d/n`, an IPv6 address, or one with `/n`. -/
def IpRange.parse? (s : String) : Option IpRange := do
  match s.trimAscii.toString.splitOn "/" with
  | [a] =>
    let addr ← parseIp? a
    pure { addr, prefixLen := (ipBits addr).2 }
  | [a, n] =>
    let addr ← parseIp? a
    let n ← n.toNat?
    if n > (ipBits addr).2 then none
    pure { addr, prefixLen := n }
  | _ => none

/-- Whether `a` is in `r`. An IPv4 range and an IPv6 address (or the other way round) never
    match, except through the IPv4-mapped form `ipBits` folds into IPv4. -/
def IpRange.contains (r : IpRange) (a : IPAddr) : Bool :=
  let (rn, rw) := ipBits r.addr
  let (an, aw) := ipBits a
  let shift := rw - min r.prefixLen rw
  rw == aw && rn >>> shift == an >>> shift

/-- The client a request is from: `peer`, unless `peer` is a trusted proxy, in which case the
    rightmost address in `forwardedFor` (every `X-Forwarded-For` line, in the order received) that
    is not itself a trusted proxy. An entry that does not parse ends the walk at the hop that wrote
    it, which is a trusted one — a proxy that cannot be understood is not taken at its word. -/
def clientAddr (trusted : Array IpRange) (peer : IPAddr) (forwardedFor : Array String) : IPAddr :=
  let isTrusted (a : IPAddr) := trusted.any (·.contains a)
  if !isTrusted peer then peer else
  let hops := forwardedFor.toList.flatMap (·.splitOn ",") |>.reverse
  go isTrusted peer hops
where
  go (isTrusted : IPAddr → Bool) (current : IPAddr) : List String → IPAddr
    | [] => current
    | h :: rest =>
      match parseIp? h with
      | none => current
      | some a => if isTrusted a then go isTrusted a rest else a

/-- Lowercase hex for one IPv6 group, without leading zeros. -/
private def hexGroup (n : Nat) : String := String.ofList (Nat.toDigits 16 n)

/-- The key a per-client limit counts under. An IPv4 address is one client; an IPv6 client is its
    `/64`, the smallest block a network is normally handed, so that one host cannot become millions
    of clients by walking the interface ids it is free to use. -/
def clientKey (a : IPAddr) : String :=
  match ipBits a with
  | (n, 32) => s!"{n >>> 24}.{(n >>> 16) % 256}.{(n >>> 8) % 256}.{n % 256}"
  | (n, _) =>
    let groups := (List.range 4).reverse.map fun i => hexGroup ((n >>> (64 + 16 * i)) % 65536)
    ":".intercalate groups ++ "::/64"

end Taxis.Http
