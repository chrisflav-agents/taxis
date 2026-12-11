import Taxis.Server.Auth
import Taxis.Oidc
import Std.Time

/-!
# OpenID Connect sign-in

Sign-in with any configured OpenID Connect provider (`[[auth.oidc]]`): pyle, Google (which
`[auth.google]` now stands for), or anything else that speaks the protocol.

**The flow.** `GET /auth/oidc/<name>/login` reads the provider's discovery document, records a
sign-in under way (`oidc_logins`: a fresh `state`, `nonce` and PKCE verifier) and sends the
browser to the authorization endpoint with the `S256` challenge. The provider sends it back to
`/auth/oidc/<name>/callback`, which consumes that record, exchanges the code (with the verifier)
at the token endpoint, verifies the ID token — signature against the provider's JWKS, then `iss`,
`aud`, `exp`/`iat` and the `nonce` — and signs the person in as the actor `Db.signInIdentity`
picks for the token's `(iss, sub)`.

**Binding to the browser.** `state` alone stops a forged callback, not a *replayed* one: someone
who starts a sign-in with their own account and has a victim's browser follow the callback URL
would sign the victim in as themselves. So the login also sets a random `taxis_oidc` cookie and
records its hash with the state, and the callback is only honoured in the browser that holds it.
The cookie is reused across sign-ins, so two tabs signing in at once do not undo each other.

**Linking.** `/auth/oidc/<name>/login?link=1`, from a signed-in session, links the provider
account to the signed-in actor instead of signing in. It is how an account that signs in some
other way (GitHub, the password) gains an OpenID Connect identity.

**Keys.** The JWKS is cached per provider and fetched again when a token names a key that is not
in it (a provider rotating its keys), at most once every `jwksRefetchGap` seconds.
-/

open Lean

namespace Taxis.Server

/-- Clock skew allowed on `exp` and `iat`, in seconds. -/
def oidcLeeway : Int := 60

/-- How long a discovery document is used before it is read again, in seconds. -/
def discoveryTtl : Int := 3600

/-- The least time between two JWKS fetches prompted by an unknown key, in seconds. -/
def jwksRefetchGap : Int := 10

/-- The browser-binding cookie of a sign-in under way. -/
def bindingCookieName : String := "taxis_oidc"

/-- Seconds since the epoch. -/
def nowSeconds : IO Int := do
  return (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.toInt

/-- The redirect URI of a provider. -/
def _root_.Taxis.OidcProvider.redirectUri (p : OidcProvider) (c : Config) : String :=
  c.publicBaseUrl ++ p.callbackPath

/-- The `iss` values a provider's ID tokens may carry. Google's documentation allows its issuer
    without the scheme, and its tokens have been seen to carry either. -/
def _root_.Taxis.OidcProvider.acceptedIssuers (p : OidcProvider) : Array String :=
  if p.issuer == googleIssuer then #[p.issuer, "accounts.google.com"] else #[p.issuer]

/-- A fresh PKCE code verifier: 32 random bytes, base64url, 43 characters (RFC 7636 §4.1). -/
def pkceVerifier : IO String := do
  return Crypto.base64UrlEncode (← randomBytes 32)

/-- An `application/x-www-form-urlencoded` body or query. -/
def formEncode (params : List (String × String)) : String :=
  "&".intercalate (params.map fun (k, v) => s!"{urlEncode k}={urlEncode v}")

private def updateCache (ctx : AppContext) (name : String)
    (f : OidcCacheEntry → OidcCacheEntry) : IO Unit :=
  ctx.oidcCache.modify fun m => m.insert name (f (m.getD name {}))

/-- The provider's discovery document, from the cache while it is fresh. -/
def oidcDiscover (ctx : AppContext) (p : OidcProvider) : IO (Except String Oidc.Discovery) := do
  let now ← nowSeconds
  if let some (d, fetched) := ((← ctx.oidcCache.get).getD p.name {}).discovery then
    if now - fetched < discoveryTtl then return .ok d
  match ← ctx.http "GET" (Oidc.discoveryUrl p.issuer) #[("Accept", "application/json")] none with
  | .error e => return .error s!"could not read {p.label}'s discovery document: {e}"
  | .ok j =>
    match Oidc.Discovery.parse p.issuer j with
    | .error e => return .error s!"{p.label}: {e}"
    | .ok d =>
      updateCache ctx p.name fun c => { c with discovery := some (d, now) }
      return .ok d

/-- Fetch the provider's signing keys and cache them. -/
private def fetchKeys (ctx : AppContext) (p : OidcProvider) (d : Oidc.Discovery) :
    IO (Except String (Array Oidc.Jwk)) := do
  match ← ctx.http "GET" d.jwksUri #[("Accept", "application/json")] none with
  | .error e => return .error s!"could not read {p.label}'s signing keys: {e}"
  | .ok j =>
    let keys := Oidc.parseJwks j
    let now ← nowSeconds
    updateCache ctx p.name fun c => { c with keys, keysAt := now }
    return .ok keys

/-- Verify an ID token from `p` with the cached keys, fetching them on first use, and once more
    when the token names a key the cache does not hold. -/
def oidcVerifyIdToken (ctx : AppContext) (p : OidcProvider) (d : Oidc.Discovery)
    (e : Oidc.Expect) (token : String) : IO (Except String Oidc.Claims) := do
  let entry := (← ctx.oidcCache.get).getD p.name {}
  let (keys, fresh) ← if entry.keysAt == 0 then
      match ← fetchKeys ctx p d with
      | .ok ks => pure (ks, true)
      | .error err => return .error err
    else pure (entry.keys, false)
  match Oidc.verifyIdToken keys e token with
  | .ok c => return .ok c
  | .error (.unknownKey kid) =>
    if fresh || (← nowSeconds) - entry.keysAt < jwksRefetchGap then
      return .error (Oidc.SigError.unknownKey kid).message
    match ← fetchKeys ctx p d with
    | .error err => return .error err
    | .ok ks => return (Oidc.verifyIdToken ks e token).mapError (·.message)
  | .error err => return .error err.message

private def isHexToken (s : String) : Bool :=
  s.length == 64 && s.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- `GET /auth/oidc/<name>/login` (and `/auth/google/login` for `[auth.google]`): start a sign-in,
    or with `?link=1` a link of another account to the signed-in actor. -/
def oidcLoginH (ctx : AppContext) (req : Req) (name : String) : ApiM ApiResponse := do
  let some p := ctx.config.oidcProvider? name
    | fail (.notFound s!"no sign-in provider named '{name}'")
  let linkTo ← if req.query "link" == some "1" then
      match req.actor with
      | some a => pure (some a.id)
      | none => fail (.unauthorized "sign in first to link another account")
    else pure none
  let d ← match ← liftIO (oidcDiscover ctx p) with
    | .ok d => pure d
    | .error e => fail (.server e)
  let state ← liftIO randomToken
  let nonce ← liftIO randomToken
  let verifier ← liftIO pkceVerifier
  let binding ← match req.cookie bindingCookieName with
    | some b => if isHexToken b then pure b else liftIO randomToken
    | none => liftIO randomToken
  ctx.dbM (Db.createOidcLogin · state
    { provider := p.name, nonce, verifier, binding := Crypto.sha256Hex binding, linkActorId := linkTo })
  let params := [("response_type", "code"), ("client_id", p.clientId),
    ("redirect_uri", p.redirectUri ctx.config), ("scope", " ".intercalate p.scopes.toList),
    ("state", state), ("nonce", nonce), ("code_challenge", Oidc.pkceChallenge verifier),
    ("code_challenge_method", "S256")] ++ (p.prompt.map (("prompt", ·))).toList
  let sep := if d.authorizationEndpoint.contains '?' then "&" else "?"
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  let cookie := s!"{bindingCookieName}={binding}; Path=/auth; HttpOnly; SameSite=Lax; Max-Age={Db.loginTtl}" ++
    (if secure then "; Secure" else "")
  redirect s!"{d.authorizationEndpoint}{sep}{formEncode params}" (some cookie)

/-- The token request for an authorization code: the form, and the headers carrying the client's
    credentials. `client_secret_basic` where the provider takes it (the specification's default),
    `client_secret_post` where it takes only that, and a public client sends its `client_id` and
    proves itself with the PKCE verifier alone. -/
def tokenRequest (p : OidcProvider) (d : Oidc.Discovery) (redirectUri code verifier : String) :
    String × Array (String × String) :=
  let base := [("grant_type", "authorization_code"), ("code", code),
    ("redirect_uri", redirectUri), ("code_verifier", verifier)]
  let hdrs := #[("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json")]
  match p.clientSecret with
  | none => (formEncode (base ++ [("client_id", p.clientId)]), hdrs)
  | some secret =>
    if !d.tokenEndpointAuthMethods.contains "client_secret_basic" &&
        d.tokenEndpointAuthMethods.contains "client_secret_post" then
      (formEncode (base ++ [("client_id", p.clientId), ("client_secret", secret)]), hdrs)
    else
      let creds := Crypto.base64Encode s!"{urlEncode p.clientId}:{urlEncode secret}".toUTF8
      (formEncode base, hdrs.push ("Authorization", s!"Basic {creds}"))

/-- Fill in from the userinfo endpoint what the ID token left out (some providers put the email
    only there). Only a response for the same `sub` is used (Core §5.3.2). Best effort: a failure
    leaves the claims as they were. -/
private def withUserinfo (ctx : AppContext) (d : Oidc.Discovery) (accessToken : Option String)
    (c : Oidc.Claims) : IO Oidc.Claims := do
  if c.email.isSome then return c
  let (some url, some tok) := (d.userinfoEndpoint, accessToken) | return c
  match ← ctx.http "GET" url #[("Authorization", s!"Bearer {tok}"), ("Accept", "application/json")] none with
  | .error _ => return c
  | .ok j =>
    if (j.getObjValAs? String "sub").toOption != some c.sub then return c
    return { c with
      email := (j.getObjValAs? String "email").toOption
      emailVerified := Oidc.readVerified j
      name := c.name <|> (j.getObjValAs? String "name").toOption }

/-- `GET /auth/oidc/<name>/callback` (and `/auth/google/callback` for `[auth.google]`). -/
def oidcCallbackH (ctx : AppContext) (req : Req) (name : String) : ApiM ApiResponse := do
  let some p := ctx.config.oidcProvider? name
    | fail (.notFound s!"no sign-in provider named '{name}'")
  if let some err := req.query "error" then
    let desc := (req.query "error_description").map (s!": {·}") |>.getD ""
    fail (.unauthorized s!"{p.label} did not sign you in ({err}{desc})")
  let some state := req.query "state" | fail (.badRequest "missing state")
  let some code := req.query "code" | fail (.badRequest "missing authorization code")
  let some login ← ctx.dbM (Db.takeOidcLogin · state)
    | fail (.unauthorized "this sign-in has expired or was already used — start it again")
  if login.provider != p.name then
    fail (.unauthorized "this sign-in was started with another provider")
  match req.cookie bindingCookieName with
  | some b => if Crypto.sha256Hex b != login.binding then
      fail (.unauthorized "this sign-in was started in another browser")
  | none => fail (.unauthorized "this sign-in was started in another browser")
  -- RFC 9207: a provider that names itself must name the one this sign-in went to.
  if let some iss := req.query "iss" then
    unless p.acceptedIssuers.contains iss do
      fail (.unauthorized s!"the sign-in response came from '{iss}', not {p.label}")
  let d ← match ← liftIO (oidcDiscover ctx p) with
    | .ok d => pure d
    | .error e => fail (.server e)
  let (form, headers) := tokenRequest p d (p.redirectUri ctx.config) code login.verifier
  let tokens ← match ← liftIO (ctx.http "POST" d.tokenEndpoint headers (some form)) with
    | .ok j => pure j
    | .error e => fail (.unauthorized s!"{p.label} refused the code: {e}")
  let some idToken := (tokens.getObjValAs? String "id_token").toOption
    | fail (.unauthorized s!"{p.label} returned no ID token")
  let now ← liftIO nowSeconds
  let expect : Oidc.Expect :=
    { issuers := p.acceptedIssuers, clientId := p.clientId, nonce := login.nonce, now,
      leeway := oidcLeeway }
  let claims ← match ← liftIO (oidcVerifyIdToken ctx p d expect idToken) with
    | .ok c => pure c
    | .error e => fail (.unauthorized s!"{p.label}'s ID token was not accepted: {e}")
  let claims ← liftIO (withUserinfo ctx d (tokens.getObjValAs? String "access_token").toOption claims)
  -- Identities are keyed by the configured issuer, not by the spelling this token used, so that
  -- Google's two spellings are one identity.
  let signIn : Db.SignInClaims :=
    { provider := p.name, issuer := p.issuer, subject := claims.sub, email := claims.email,
      emailVerified := claims.emailVerified, name := claims.name }
  let actor ← match ← ctx.dbM (Db.signInIdentity · signIn p.linkVerifiedEmail login.linkActorId) with
    | .ok (a, _) => pure a
    | .error e => fail (.forbidden e)
  -- Bootstrap: configured admin emails are granted admin on sign-in — on the provider's word that
  -- the address is the person's, never on an unverified one.
  let actor ← ctx.dbM fun db => do
    if ctx.config.adminEmails.contains actor.email && !actor.admin &&
        claims.email == some actor.email && claims.emailVerified then
      Db.setActorAdmin db actor.id true
      pure { actor with admin := true }
    else pure actor
  -- Linking keeps the session there is; signing in starts a new one.
  if login.linkActorId.isSome then
    return { status := .found, body := Json.mkObj [], headers := #[("Location", "/")] }
  let token ← liftIO randomToken
  ctx.dbM (fun db => Db.createSession db token actor.id sessionTtl)
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  pure { status := .found, body := Json.mkObj [],
         headers := #[("Location", "/"), ("Set-Cookie", sessionCookie token secure)] }

/-- `GET /actors/<id>/identities`: an actor's linked OpenID Connect identities. Administrators
    only — a subject is a provider account id. -/
def listIdentitiesH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  unless (req.actor.map (·.admin)).getD false do fail (.forbidden "admin privileges required")
  let some _ ← ctx.readM (Db.getActor · ⟨id⟩) | fail (.notFound s!"actor {id} not found")
  ok (toJson (← ctx.readM (Db.listIdentities · ⟨id⟩)))

/-- `DELETE /actors/<id>/identities?issuer=…&subject=…`: unlink one. Administrators only. -/
def unlinkIdentityH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  unless (req.actor.map (·.admin)).getD false do fail (.forbidden "admin privileges required")
  let some issuer := req.query "issuer" | fail (.badRequest "missing issuer")
  let some subject := req.query "subject" | fail (.badRequest "missing subject")
  if ← ctx.dbM (Db.unlinkIdentity · ⟨id⟩ issuer subject) then ok (Json.mkObj [("ok", true)])
  else fail (.notFound "no such identity on this actor")

end Taxis.Server
