import Lean.Data.Json
import Taxis.Crypto.Base64
import Taxis.Crypto.Rsa
import Taxis.Crypto.P256

/-!
# OpenID Connect: the pure part

What a relying party has to get right about OpenID Connect that does not involve the network:
reading a provider's discovery document, reading its JSON Web Key Set, and deciding whether an ID
token is one this provider issued to this client for this sign-in. The handlers in
`Taxis.Server.Oidc` do the fetching and keep the cache; everything here is a function of its
inputs, so the test suite can drive it with a key pair of its own.

**Algorithms.** `RS256` and `ES256`, which between them cover Google (RS256 only) and pyle (ES256
by default, RS256 per client). Anything else is refused, and two refusals are worth naming:
`alg: none`, which is an unsigned token, and the `HS*` family, which would have a token verified
with the provider's *public* key as an HMAC secret — the algorithm-confusion attack. Neither is
reachable here, since only a key of the type the algorithm names is ever tried (an RSA key for
`RS256`, a P-256 key for `ES256`) and no HMAC verifier exists at all.
-/

open Lean

namespace Taxis.Oidc

/-! ## Keys -/

/-- A signature algorithm we verify. -/
inductive Alg where
  | rs256
  | es256
deriving Repr, BEq, DecidableEq

def Alg.name : Alg → String
  | .rs256 => "RS256"
  | .es256 => "ES256"

def Alg.ofName? : String → Option Alg
  | "RS256" => some .rs256
  | "ES256" => some .es256
  | _ => none

/-- A public key from a JWKS. -/
inductive PublicKey where
  | rsa (key : Crypto.RsaPublicKey)
  /-- A P-256 point, already checked to be on the curve. -/
  | p256 (x y : Nat)
deriving Repr, BEq

/-- One usable entry of a JSON Web Key Set. -/
structure Jwk where
  kid : Option String
  /-- The key's own `alg`, when it names one; a token signed with another is not tried with it. -/
  alg : Option String
  key : PublicKey
deriving Repr

/-- Which algorithm a key is good for. -/
def PublicKey.alg : PublicKey → Alg
  | .rsa _ => .rs256
  | .p256 .. => .es256

private def b64Nat? (j : Json) (field : String) : Option Nat := do
  let s ← (j.getObjValAs? String field).toOption
  let bytes ← Crypto.base64UrlDecode? s
  if bytes.size == 0 then none
  pure (Crypto.natOfBytes bytes)

/-- Read one JWK. `none` for any key this server would not verify with: not a signing key, a
    symmetric (`oct`) key, an unsupported type or curve, an RSA modulus under 2048 bits, an EC
    point off the curve. Such keys are skipped, not fatal, since a provider's set may well hold
    keys for other purposes. -/
def Jwk.parse? (j : Json) : Option Jwk := do
  let kty ← (j.getObjValAs? String "kty").toOption
  let use := (j.getObjValAs? String "use").toOption
  if use.isSome && use != some "sig" then none
  let kid := (j.getObjValAs? String "kid").toOption
  let alg := (j.getObjValAs? String "alg").toOption
  let key ← match kty with
    | "RSA" => do
      let k : Crypto.RsaPublicKey := { n := ← b64Nat? j "n", e := ← b64Nat? j "e" }
      if k.acceptable then some (PublicKey.rsa k) else none
    | "EC" => do
      if (j.getObjValAs? String "crv").toOption != some "P-256" then none
      let x ← b64Nat? j "x"
      let y ← b64Nat? j "y"
      if Crypto.P256.onCurve x y then some (PublicKey.p256 x y) else none
    | _ => none
  -- A key that names an algorithm must name the one its type is for.
  if let some a := alg then
    if Alg.ofName? a != some key.alg then none
  pure { kid, alg, key }

/-- The usable keys of a JWKS document (`{"keys": [...]}`). -/
def parseJwks (j : Json) : Array Jwk :=
  match j.getObjValAs? (Array Json) "keys" with
  | .ok ks => ks.filterMap Jwk.parse?
  | .error _ => #[]

/-! ## Tokens -/

/-- A JWS in compact serialisation, split and decoded but not yet verified. -/
structure Jws where
  header : Json
  payload : Json
  /-- `header.payload`, exactly as received: what the signature is over. -/
  signingInput : String
  signature : ByteArray

/-- Split and decode a compact JWS. -/
def Jws.decode (token : String) : Except String Jws := do
  let [h, p, s] := token.splitOn "." | throw "not a JWS: expected three dot-separated parts"
  let some hs := Crypto.base64UrlDecodeString? h | throw "malformed JWS header encoding"
  let some ps := Crypto.base64UrlDecodeString? p | throw "malformed JWS payload encoding"
  let some sig := Crypto.base64UrlDecode? s | throw "malformed JWS signature encoding"
  let header ← (Json.parse hs).mapError (s!"malformed JWS header: {·}")
  let payload ← (Json.parse ps).mapError (s!"malformed JWS payload: {·}")
  pure { header, payload, signingInput := s!"{h}.{p}", signature := sig }

/-- Why a signature was not accepted. `unknownKey` is the one case worth refetching the JWKS for:
    the provider may have rotated in a key we have not seen yet. -/
inductive SigError where
  | unknownKey (kid : Option String)
  | invalid (msg : String)
deriving Repr, BEq

def SigError.message : SigError → String
  | .unknownKey (some k) => s!"ID token signed with unknown key '{k}'"
  | .unknownKey none => "ID token signed with no key in the provider's key set"
  | .invalid m => m

/-- Check a JWS's signature against a key set. -/
def Jws.verify (jws : Jws) (keys : Array Jwk) : Except SigError Unit := do
  let algName ← match jws.header.getObjValAs? String "alg" with
    | .ok a => pure a
    | .error _ => throw (.invalid "ID token header has no alg")
  let some alg := Alg.ofName? algName
    | throw (.invalid s!"ID token algorithm '{algName}' is not accepted (only RS256 and ES256)")
  -- `crit` names extensions the verifier must understand; we understand none.
  if (jws.header.getObjVal? "crit").toOption.isSome then
    throw (.invalid "ID token header has critical extensions")
  let kid := (jws.header.getObjValAs? String "kid").toOption
  let candidates := keys.filter fun k =>
    k.key.alg == alg && (kid.isNone || k.kid == kid)
  if candidates.isEmpty then throw (.unknownKey kid)
  let msg := jws.signingInput.toUTF8
  let ok := candidates.any fun k => match k.key with
    | .rsa key => Crypto.rsaVerifySha256 key msg jws.signature
    | .p256 x y => Crypto.P256.verify x y msg jws.signature
  unless ok do throw (.invalid "ID token signature does not verify")

/-- What an ID token has to match. -/
structure Expect where
  /-- Accepted `iss` values: the configured issuer, and for Google its scheme-less spelling. -/
  issuers : Array String
  clientId : String
  nonce : String
  /-- Seconds since the epoch. -/
  now : Int
  /-- Allowed clock skew, in seconds. -/
  leeway : Int := 60

/-- The claims sign-in needs out of a verified ID token. -/
structure Claims where
  issuer : String
  sub : String
  email : Option String := none
  emailVerified : Bool := false
  name : Option String := none
deriving Repr, BEq

/-- `email_verified` is a boolean by the specification, and a string `"true"` from a few providers
    that predate it. -/
def readVerified (j : Json) : Bool :=
  match j.getObjVal? "email_verified" with
  | .ok (.bool b) => b
  | .ok (.str s) => s == "true"
  | _ => false

private def intClaim? (j : Json) (k : String) : Option Int :=
  match j.getObjVal? k with
  | .ok (.num n) => some (n.mantissa / (10 ^ n.exponent : Nat))
  | _ => none

/-- Validate an ID token's claims (OpenID Connect Core §3.1.3.7): issuer, audience (and `azp`),
    expiry, issue time and `nbf` (when present) with leeway, and the nonce of this sign-in. -/
def validateClaims (e : Expect) (j : Json) : Except String Claims := do
  let iss ← (j.getObjValAs? String "iss").mapError fun _ => "ID token has no iss"
  unless e.issuers.contains iss do throw s!"ID token issuer '{iss}' is not the configured issuer"
  let sub ← (j.getObjValAs? String "sub").mapError fun _ => "ID token has no sub"
  if sub.isEmpty then throw "ID token has an empty sub"
  let auds : Array String ← match j.getObjVal? "aud" with
    | .ok (.str a) => pure #[a]
    | .ok (.arr xs) => pure (xs.filterMap fun | .str a => some a | _ => none)
    | _ => throw "ID token has no aud"
  unless auds.contains e.clientId do throw "ID token was issued to another client (aud)"
  match (j.getObjValAs? String "azp").toOption with
  | some azp => if azp != e.clientId then throw "ID token was issued to another client (azp)"
  | none => if auds.size > 1 then throw "ID token has several audiences and no azp"
  let some exp := intClaim? j "exp" | throw "ID token has no exp"
  if exp + e.leeway ≤ e.now then throw "ID token has expired"
  let some iat := intClaim? j "iat" | throw "ID token has no iat"
  if iat > e.now + e.leeway then throw "ID token was issued in the future (iat)"
  if let some nbf := intClaim? j "nbf" then
    if nbf > e.now + e.leeway then throw "ID token is not valid yet (nbf)"
  match (j.getObjValAs? String "nonce").toOption with
  | some n => if n != e.nonce then throw "ID token nonce does not match this sign-in"
  | none => throw "ID token has no nonce"
  pure { issuer := iss, sub
         email := (j.getObjValAs? String "email").toOption
         emailVerified := readVerified j
         name := (j.getObjValAs? String "name").toOption <|>
           (j.getObjValAs? String "preferred_username").toOption }

/-- Verify an ID token: signature against `keys`, then the claims against `e`. -/
def verifyIdToken (keys : Array Jwk) (e : Expect) (token : String) : Except SigError Claims := do
  let jws ← (Jws.decode token).mapError SigError.invalid
  jws.verify keys
  (validateClaims e jws.payload).mapError SigError.invalid

/-! ## Discovery -/

/-- The parts of a provider's `/.well-known/openid-configuration` that sign-in uses. -/
structure Discovery where
  issuer : String
  authorizationEndpoint : String
  tokenEndpoint : String
  jwksUri : String
  userinfoEndpoint : Option String := none
  /-- Empty when the document does not say, which RFC 8414 reads as "unknown", not "none". -/
  codeChallengeMethods : Array String := #[]
  /-- Defaults to `client_secret_basic`, as OpenID Connect Discovery §3 specifies. -/
  tokenEndpointAuthMethods : Array String := #["client_secret_basic"]
  /-- `authorization_response_iss_parameter_supported`: the provider names itself in its
      authorization responses (RFC 9207), so a response without `iss` is not from it. -/
  issParameterSupported : Bool := false
deriving Repr, BEq

/-- The discovery URL for an issuer. -/
def discoveryUrl (issuer : String) : String :=
  let base := if issuer.endsWith "/" then (issuer.dropEnd 1).toString else issuer
  s!"{base}/.well-known/openid-configuration"

/-- Whether an endpoint may be used for a provider whose issuer is `issuer`: `https`, unless the
    issuer itself is plain `http` on a loopback address (a provider on the developer's machine). -/
def endpointAllowed (issuer url : String) : Bool :=
  url.startsWith "https://" ||
    (url.startsWith "http://" &&
      (issuer.startsWith "http://localhost" || issuer.startsWith "http://127.0.0.1"))

/-- Read a discovery document, which must be for `issuer` exactly (Discovery §4.3: a document
    naming another issuer is not to be used). -/
def Discovery.parse (issuer : String) (j : Json) : Except String Discovery := do
  let str (k : String) : Except String String :=
    (j.getObjValAs? String k).mapError fun _ => s!"discovery document has no {k}"
  let strs (k : String) : Option (Array String) :=
    (j.getObjValAs? (Array String) k).toOption
  let iss ← str "issuer"
  unless iss == issuer do
    throw s!"discovery document is for issuer '{iss}', not the configured '{issuer}'"
  let d : Discovery := {
    issuer := iss
    authorizationEndpoint := ← str "authorization_endpoint"
    tokenEndpoint := ← str "token_endpoint"
    jwksUri := ← str "jwks_uri"
    userinfoEndpoint := (j.getObjValAs? String "userinfo_endpoint").toOption
    codeChallengeMethods := (strs "code_challenge_methods_supported").getD #[]
    tokenEndpointAuthMethods := (strs "token_endpoint_auth_methods_supported").getD #["client_secret_basic"]
    issParameterSupported :=
      (j.getObjValAs? Bool "authorization_response_iss_parameter_supported").toOption.getD false }
  for url in [d.authorizationEndpoint, d.tokenEndpoint, d.jwksUri] ++ d.userinfoEndpoint.toList do
    unless endpointAllowed issuer url do throw s!"discovery document names a non-https endpoint: {url}"
  if !d.codeChallengeMethods.isEmpty && !d.codeChallengeMethods.contains "S256" then
    throw "provider does not support PKCE with S256"
  pure d

/-! ## PKCE -/

/-- The `S256` code challenge for a verifier (RFC 7636 §4.2). -/
def pkceChallenge (verifier : String) : String :=
  Crypto.base64UrlEncode (Crypto.sha256 verifier.toUTF8)

end Taxis.Oidc
