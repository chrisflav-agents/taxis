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
would sign the victim in as themselves. So the login also sets a random binding cookie
(`__Host-taxis_oidc` on https) and records its hash with the state, and the callback is only
honoured in the browser that holds it. The cookie is fresh for every sign-in started.

**Linking.** `POST /auth/oidc/<name>/link` links the provider account to the signed-in actor
instead of signing in. It is how an account that signs in some other way (GitHub)
gains an OpenID Connect identity, and a link is a lasting way into the account, so it is held to
more than a sign-in:
- only the browser session counts, never an API token: a token is a bot's credential, or a
  leaked one, and must not be convertible into a sign-in that outlives it;
- it is a `POST` that must come from the tracker's own pages (`sameOrigin`), answered with the
  URL to go to, so another site cannot start one in a signed-in browser;
- the provider is asked to have the person sign in again (`prompt=login`), so the account linked
  is the one they typed in, not whichever the provider had at hand;
- the callback is honoured only while the browser still holds a session of the actor the link
  was started for.

**Keys.** The JWKS is cached per provider for `jwksTtl` seconds, so a key the provider has retired
stops being accepted, and fetched again sooner when a token names a key that is not in it (a
provider rotating its keys), at most once every `jwksRefetchGap` seconds.
-/

open Lean

namespace Taxis.Server

/-- Clock skew allowed on `exp` and `iat`, in seconds. -/
def oidcLeeway : Int := 60

/-- How long a discovery document is used before it is read again, in seconds. -/
def discoveryTtl : Int := 3600

/-- How long a provider's signing keys are used before they are read again, in seconds. -/
def jwksTtl : Int := 3600

/-- The least time between two JWKS fetches prompted by an unknown key, in seconds. -/
def jwksRefetchGap : Int := 10

/-- How long a failure to read a discovery document is remembered, in seconds. -/
def discoveryFailureTtl : Int := 30

/-- The browser-binding cookie of a sign-in under way. On https it carries the `__Host-` prefix,
    which the browser honours only for a `Secure`, `Path=/` cookie set without a `Domain` — so a
    neighbouring subdomain cannot plant one. -/
def bindingCookieName (secure : Bool) : String :=
  if secure then "__Host-taxis_oidc" else "taxis_oidc"

/-- The `Set-Cookie` value for a sign-in's binding cookie. -/
def bindingCookie (binding : String) (secure : Bool) : String :=
  s!"{bindingCookieName secure}={binding}; Path=/; HttpOnly; SameSite=Lax; Max-Age={Db.loginTtl}" ++
    (if secure then "; Secure" else "")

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
  let entry := (← ctx.oidcCache.get).getD p.name {}
  if let some (d, fetched) := entry.discovery then
    if now - fetched < discoveryTtl then return .ok d
  if let some (e, failed) := entry.discoveryFailure then
    if now - failed < discoveryFailureTtl then return .error e
  let result ← match ← ctx.http "GET" (Oidc.discoveryUrl p.issuer) #[("Accept", "application/json")] none with
    | .error e => pure (.error s!"could not read {p.label}'s discovery document: {e}")
    | .ok j => pure ((Oidc.Discovery.parse p.issuer j).mapError (s!"{p.label}: {·}"))
  match result with
  | .ok d => updateCache ctx p.name fun c => { c with discovery := some (d, now), discoveryFailure := none }
  | .error e => updateCache ctx p.name fun c => { c with discoveryFailure := some (e, now) }
  return result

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

/-- Verify an ID token from `p` with the cached keys, fetching them on first use and once they are
    older than `jwksTtl`, and once more when the token names a key the cache does not hold. When
    reading them again after `jwksTtl` fails, the keys read before are used meanwhile: a provider
    that is briefly unreachable does not stop sign-ins with keys it has not retired. -/
def oidcVerifyIdToken (ctx : AppContext) (p : OidcProvider) (d : Oidc.Discovery)
    (e : Oidc.Expect) (token : String) : IO (Except String Oidc.Claims) := do
  let entry := (← ctx.oidcCache.get).getD p.name {}
  let (keys, fresh) ← if entry.keysAt == 0 || (← nowSeconds) - entry.keysAt ≥ jwksTtl then
      match ← fetchKeys ctx p d with
      | .ok ks => pure (ks, true)
      | .error err =>
        if entry.keysAt == 0 then return .error err
        IO.eprintln s!"[taxis] {err}; using the signing keys read before"
        -- Counted as fresh: the fetch was just tried, so an unknown key does not try it again.
        pure (entry.keys, true)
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

/-- Start a sign-in — or, with `linkTo`, a link to that actor — with `p`: read its discovery
    document, record the sign-in under way, and return the URL to send the browser to and the
    binding cookie to set. Nothing is recorded unless discovery succeeded. -/
private def startOidcLogin (ctx : AppContext) (req : Req) (p : OidcProvider)
    (linkTo : Option ActorId) : ApiM (String × String) := do
  let d ← match ← liftIO (oidcDiscover ctx p) with
    | .ok d => pure d
    | .error e => fail (.server e)
  let state ← liftIO randomToken
  let nonce ← liftIO randomToken
  let verifier ← liftIO pkceVerifier
  let binding ← liftIO randomToken
  let recorded ← ctx.dbM (Db.createOidcLogin · state
    { provider := p.name, nonce, verifier, binding := Crypto.sha256Hex binding, linkActorId := linkTo }
    (req.client.getD ""))
  unless recorded do
    fail (.tooManyRequests s!"too many sign-ins with {p.label} have been started from your network \
      — wait a few minutes and try again" 60)
  -- A link must be made by the person typing into the provider now, not by a remembered session.
  let prompt := if linkTo.isSome then some "login" else p.prompt
  let params := [("response_type", "code"), ("client_id", p.clientId),
    ("redirect_uri", p.redirectUri ctx.config), ("scope", " ".intercalate p.scopes.toList),
    ("state", state), ("nonce", nonce), ("code_challenge", Oidc.pkceChallenge verifier),
    ("code_challenge_method", "S256")] ++ (prompt.map (("prompt", ·))).toList
  let sep := if d.authorizationEndpoint.contains '?' then "&" else "?"
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  return (s!"{d.authorizationEndpoint}{sep}{formEncode params}", bindingCookie binding secure)

/-- `GET /auth/oidc/<name>/login` (and `/auth/google/login` for `[auth.google]`): start a sign-in.
    A redirect to the provider, or — for the sign-in screen, which asks with
    `Accept: application/json` so that it can show a refusal (a `429`) instead of navigating to
    it — `{"url": …}` with the same cookie. -/
def oidcLoginH (ctx : AppContext) (req : Req) (name : String) : ApiM ApiResponse := do
  let some p := ctx.config.oidcProvider? name
    | fail (.notFound s!"no sign-in provider named '{name}'")
  if req.query "link" |>.isSome then
    fail (.badRequest s!"linking an account is started with POST /auth/oidc/{name}/link")
  let (url, cookie) ← startOidcLogin ctx req p none
  if (req.header "accept").any (·.contains "application/json") then
    pure { body := Json.mkObj [("url", url)], headers := #[("Set-Cookie", cookie)] }
  else redirect url (some cookie)

/-- The scheme, host and port of a URL: what an `Origin` header carries. -/
def urlOrigin (url : String) : String :=
  match url.splitOn "://" with
  | [scheme, rest] => s!"{scheme}://{(rest.splitOn "/").headD ""}"
  | _ => url

/-- Whether a request comes from the tracker's own pages. `Sec-Fetch-Site` where the browser
    sends it (a page cannot set it); otherwise `Origin`, which every current browser sends on a
    `POST`, against the configured base URL or the host the request was addressed to. A request
    carrying neither is refused: the endpoints this guards are for browsers only. -/
def sameOrigin (ctx : AppContext) (req : Req) : Bool :=
  match req.header "sec-fetch-site" with
  | some site => site == "same-origin"
  | none =>
    match req.header "origin" with
    | some o => o == urlOrigin ctx.config.publicBaseUrl ||
        (req.header "host").any fun h => o == s!"http://{h}" || o == s!"https://{h}"
    | none => false

/-- Whether a browser says this request was sent by a page of another origin: `Sec-Fetch-Site`
    other than `same-origin` (or `none`, a navigation the user started), or, from a browser that
    does not send it, an `Origin` that is not the tracker's (`sameOrigin`). A request carrying
    neither header is not a browser's and is not counted as cross-origin. -/
def crossOrigin (ctx : AppContext) (req : Req) : Bool :=
  match req.header "sec-fetch-site" with
  | some site => site != "same-origin" && site != "none"
  | none => (req.header "origin").isSome && !sameOrigin ctx req

/-- The actor of the request's browser session — the session cookie only, never a bearer token. -/
def sessionActorOf (ctx : AppContext) (req : Req) : ApiM (Option Actor) := do
  match req.sessionToken ctx.config.secureCookies with
  | some tok => ctx.readM (Db.sessionActor · tok)
  | none => pure none

/-- `POST /auth/oidc/<name>/link`: start linking an account at provider `name` to the signed-in
    actor. Answers `{"url": …}`, where the page then sends the browser. See the module comment for
    why a browser session, the same origin, and a fresh sign-in at the provider are required. -/
def oidcLinkH (ctx : AppContext) (req : Req) (name : String) : ApiM ApiResponse := do
  let some p := ctx.config.oidcProvider? name
    | fail (.notFound s!"no sign-in provider named '{name}'")
  unless sameOrigin ctx req do
    fail (.forbidden "linking an account can only be started from this tracker's own pages")
  let some actor ← sessionActorOf ctx req
    | fail (.unauthorized "sign in in the browser first to link another account (API tokens cannot link accounts)")
  let (url, cookie) ← startOidcLogin ctx req p (some actor.id)
  pure { body := Json.mkObj [("url", url)], headers := #[("Set-Cookie", cookie)] }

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
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  match req.cookie (bindingCookieName secure) with
  | some b => if Crypto.sha256Hex b != login.binding then
      fail (.unauthorized "this sign-in was started in another browser")
  | none => fail (.unauthorized "this sign-in was started in another browser")
  -- A link goes to the actor it was started for, and only while this browser is still signed in
  -- as them: signing out (or in as someone else) in between abandons it.
  if let some linkTo := login.linkActorId then
    let current ← sessionActorOf ctx req
    unless current.map (·.id) == some linkTo do
      fail (.unauthorized "this browser is no longer signed in as the account the link was started for")
  let d ← match ← liftIO (oidcDiscover ctx p) with
    | .ok d => pure d
    | .error e => fail (.server e)
  -- RFC 9207: a provider that names itself must name the one this sign-in went to, and one that
  -- says it always does must have.
  match req.query "iss" with
  | some iss =>
    unless p.acceptedIssuers.contains iss do
      fail (.unauthorized s!"the sign-in response came from '{iss}', not {p.label}")
  | none =>
    if d.issParameterSupported then
      fail (.unauthorized s!"the sign-in response does not name its issuer, which {p.label} always does")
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
    if ctx.config.isAdminEmail actor.email && !actor.admin &&
        claims.email.map (·.toLower) == some actor.email.toLower && claims.emailVerified then
      Db.setActorAdmin db actor.id true
      pure { actor with admin := true }
    else pure actor
  -- Linking keeps the session there is; signing in starts a new one.
  if login.linkActorId.isSome then
    return { status := .found, body := Json.mkObj [], headers := #[("Location", "/")] }
  let token ← liftIO randomToken
  ctx.dbM (fun db => Db.createSession db token actor.id sessionTtl)
  pure { status := .found, body := Json.mkObj [],
         headers := #[("Location", "/"), ("Set-Cookie", sessionCookie token secure)] }

/-- `GET /me/identities`: the signed-in actor's own linked OpenID Connect identities. -/
def listMyIdentitiesH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let some actor := req.actor | fail (.unauthorized "authentication required")
  ok (toJson (← ctx.readM (Db.listIdentities · actor.id)))

/-- `DELETE /me/identities?issuer=…&subject=…`: unlink one of the signed-in actor's own. -/
def unlinkMyIdentityH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let some actor := req.actor | fail (.unauthorized "authentication required")
  let some issuer := req.query "issuer" | fail (.badRequest "missing issuer")
  let some subject := req.query "subject" | fail (.badRequest "missing subject")
  if ← ctx.dbM (Db.unlinkIdentity · actor.id issuer subject) then ok (Json.mkObj [("ok", true)])
  else fail (.notFound "no such identity on your account")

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
