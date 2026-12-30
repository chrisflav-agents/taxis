import Taxis.Server.Router
import Taxis.Db
import Taxis.Crypto
import Taxis.Http.Client

/-!
# Authentication

GitHub OAuth 2.0 (authorization-code flow), the shared password, and opaque server-side sessions
stored in a `HttpOnly` cookie. OpenID Connect providers — Google among them — are in
`Taxis.Server.Oidc`. A development-only email login (`auth.devLogin`) is provided for local use
and tests, so the session/visibility machinery can be exercised without a real provider.
-/

open Lean

namespace Taxis.Server

/-- Session lifetime in seconds (7 days). -/
def sessionTtl : Int64 := 604800

/-! ## Tokens, encoding, cookies -/

private def hexChars : Array Char := "0123456789abcdef".toList.toArray

private def toHex (bytes : ByteArray) : String := Id.run do
  let mut s := ""
  for b in bytes do
    s := (s.push hexChars[b.toNat >>> 4]!).push hexChars[b.toNat &&& 0xf]!
  return s

/-- `n` cryptographically-random bytes. -/
def randomBytes (n : Nat) : IO ByteArray := do
  let h ← IO.FS.Handle.mk "/dev/urandom" .read
  h.read n.toUSize

/-- A cryptographically-random 256-bit token, hex-encoded. -/
def randomToken : IO String := do
  pure (toHex (← randomBytes 32))

private def isUnreserved (c : Char) : Bool :=
  c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~'

/-- Percent-encode a string for use in a URL query component. -/
def urlEncode (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    if isUnreserved c then
      out := out.push c
    else
      for b in c.toString.toUTF8 do
        out := (out.push '%' |>.push hexChars[b.toNat >>> 4]!).push hexChars[b.toNat &&& 0xf]!
  return out

/-- Build the `Set-Cookie` value establishing a session. -/
def sessionCookie (token : String) (secure : Bool) : String :=
  let base := s!"{sessionCookieName secure}={token}; Path=/; HttpOnly; SameSite=Lax; Max-Age={sessionTtl}"
  if secure then base ++ "; Secure" else base

/-- Build the `Set-Cookie` value clearing the session, with the name and attributes it was set
    with (a `__Host-` cookie is only replaced by one that is `Secure` too). -/
def clearCookie (secure : Bool) : String :=
  let base := s!"{sessionCookieName secure}=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0"
  if secure then base ++ "; Secure" else base

/-! ## GitHub OAuth -/

private def githubAuthEndpoint := "https://github.com/login/oauth/authorize"
private def githubTokenEndpoint := "https://github.com/login/oauth/access_token"
private def githubUserEndpoint := "https://api.github.com/user"
/-- `GET /user`'s own `email` field is `null` unless the user has made their primary email
    public; this lists every verified address on the account so a private-email account can
    still sign in (requires the `user:email` scope, requested below). -/
private def githubEmailsEndpoint := "https://api.github.com/user/emails"

private def githubRedirectUri (ctx : AppContext) : String :=
  s!"{ctx.config.publicBaseUrl}/auth/github/callback"

/-- Headers for an authenticated `api.github.com` request — `User-Agent` is mandatory, GitHub
    rejects requests without one. -/
private def githubApiHeaders (accessToken : String) : Array (String × String) :=
  #[("Authorization", s!"Bearer {accessToken}"), ("Accept", "application/vnd.github+json"),
    ("User-Agent", "taxis")]

/-- How long a GitHub sign-in may take from the consent screen back to the callback, in seconds. -/
def githubStateTtl : Nat := 600

/-- The cookie holding a GitHub sign-in's `state`, which the callback must be handed back. On https
    it carries the `__Host-` prefix, so a neighbouring subdomain cannot plant one. -/
def githubStateCookieName (secure : Bool) : String :=
  if secure then "__Host-taxis_github" else "taxis_github"

/-- The `Set-Cookie` value for a GitHub sign-in's `state`. -/
def githubStateCookie (state : String) (secure : Bool) : String :=
  s!"{githubStateCookieName secure}={state}; Path=/; HttpOnly; SameSite=Lax; Max-Age={githubStateTtl}" ++
    (if secure then "; Secure" else "")

/-- The `Set-Cookie` value removing a GitHub sign-in's `state` cookie, so a state is used once. -/
def githubStateClearCookie (secure : Bool) : String :=
  s!"{githubStateCookieName secure}=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0" ++
    (if secure then "; Secure" else "")

/-- Redirect the user agent to GitHub's consent screen. Refused unless the *secret* is configured
    too: without it the exchange in `githubCallbackH` cannot succeed, and failing here costs a
    round trip where failing there costs a trip through GitHub's consent screen first.

    The request carries a fresh random `state`, also set as a cookie in this browser; the callback
    only completes a sign-in that comes back with the same value, i.e. one this browser started. -/
def githubLoginH (ctx : AppContext) : ApiM ApiResponse := do
  match if ctx.config.githubConfigured then ctx.config.githubClientId else none with
  | none => fail (.server "GitHub OAuth is not configured")
  | some clientId =>
    let state ← liftIO randomToken
    let params := s!"client_id={urlEncode clientId}&redirect_uri={urlEncode (githubRedirectUri ctx)}" ++
      s!"&scope={urlEncode "read:user user:email"}&state={state}"
    let secure := ctx.config.publicBaseUrl.startsWith "https"
    redirect s!"{githubAuthEndpoint}?{params}" (some (githubStateCookie state secure))

/-- The actor for an authenticated GitHub identity: the one already linked to it, else a new one.

    An actor that already has the account's email address (compared ignoring case) is linked only
    when `linkVerifiedEmail` (`auth.github.linkVerifiedEmail`) allows it. Otherwise the sign-in is
    refused: the address belongs to someone who has not yet shown that this GitHub account is
    theirs, and creating a second actor with the same address would split one person in two. -/
def upsertGithubActor (db : Db.Conn) (githubId email name : String) (linkVerifiedEmail : Bool) :
    IO (Except String Actor) := do
  match ← Db.getActorByGithubId db githubId with
  | some a => pure (.ok a)
  | none =>
    match ← Db.getActorByEmailIgnoringCase db email with
    | some a =>
      if linkVerifiedEmail then
        Db.linkGithubId db a.id githubId
        pure (.ok { a with githubId := some githubId })
      else
        pure (.error s!"an account with the address {email} already exists. Sign in the way you \
          did before, or ask an administrator")
    | none => .ok <$> Db.createActor db { email, displayName := name, githubId := some githubId }

/-- Pick a usable address from `GET /user/emails`'s response: the verified primary address, or
    else the first verified one (`GET /user` should always have exactly one primary, but a
    malformed/edge-case response shouldn't hard-fail login if any verified address exists). -/
private def primaryVerifiedEmail (emailsJson : Json) : Option String :=
  match emailsJson.getArr? with
  | .error _ => none
  | .ok entries =>
    let verified := entries.filterMap fun e =>
      let email := (e.getObjValAs? String "email").toOption
      let primary := (e.getObjValAs? Bool "primary").toOption.getD false
      let isVerified := (e.getObjValAs? Bool "verified").toOption.getD false
      if isVerified then email.map (·, primary) else none
    (verified.find? (·.2)).map Prod.fst <|> (verified[0]?.map Prod.fst)

/-- Handle GitHub's redirect back: exchange the code, load the profile (falling back to the
    verified-emails list if the primary address isn't public), establish a session. -/
def githubCallbackH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let some clientId := ctx.config.githubClientId | fail (.server "GitHub OAuth is not configured")
  let some clientSecret := ctx.config.githubClientSecret | fail (.server "GitHub OAuth is not configured")
  let some code := req.query "code" | fail (.badRequest "missing authorization code")
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  match req.query "state", req.cookie (githubStateCookieName secure) with
  | some state, some expected =>
    unless !state.isEmpty && state == expected do
      fail (.badRequest "this sign-in was not started from this browser; please sign in again")
  | _, _ => fail (.badRequest "this sign-in was not started from this browser; please sign in again")
  let form := s!"code={urlEncode code}&client_id={urlEncode clientId}&client_secret={urlEncode clientSecret}" ++
    s!"&redirect_uri={urlEncode (githubRedirectUri ctx)}"
  let tokenJson ← liftIO (Http.requestJson "POST" githubTokenEndpoint
    #[("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json"),
      ("User-Agent", "taxis")] (some form))
  let accessToken ← match tokenJson with
    | .error e => fail (.unauthorized s!"token exchange failed: {e}")
    | .ok j => match j.getObjValAs? String "access_token" with
      | .ok t => pure t
      | .error _ => fail (.unauthorized "no access_token in GitHub response")
  let profile ← liftIO (Http.requestJson "GET" githubUserEndpoint (githubApiHeaders accessToken) none)
  let (githubId, publicEmail, name) ← match profile with
    | .error e => fail (.unauthorized s!"user profile fetch failed: {e}")
    | .ok j =>
      let id := (j.getObjValAs? Int64 "id").toOption.map toString
      let email := (j.getObjValAs? String "email").toOption
      let login := (j.getObjValAs? String "login").toOption.getD ""
      let name := (j.getObjValAs? String "name").toOption.getD login
      match id with
      | some i => pure (i, email, if name.isEmpty then login else name)
      | none => fail (.unauthorized "incomplete GitHub profile")
  let email ← match publicEmail with
    | some e => pure e
    | none =>
      match ← liftIO (Http.requestJson "GET" githubEmailsEndpoint (githubApiHeaders accessToken) none) with
      | .error e => fail (.unauthorized s!"no public email and email list fetch failed: {e}")
      | .ok j => match primaryVerifiedEmail j with
        | some e => pure e
        | none => fail (.unauthorized "GitHub account has no verified email")
  let actor ← ctx.dbM (fun db => do
    match ← upsertGithubActor db githubId email name ctx.config.githubLinkVerifiedEmail with
    | .error e => pure (Except.error e)
    | .ok a =>
      -- Bootstrap: configured admin emails are granted admin on login.
      if ctx.config.adminEmails.contains a.email && !a.admin then
        Db.setActorAdmin db a.id true
      pure (Except.ok a))
  let actor ← match actor with
    | .ok a => pure a
    | .error e => fail (.forbidden e)
  let token ← liftIO randomToken
  ctx.dbM (fun db => Db.createSession db token actor.id sessionTtl)
  pure { status := .found, body := Json.mkObj [],
         headers := #[("Location", "/"), ("Set-Cookie", sessionCookie token secure),
                      ("Set-Cookie", githubStateClearCookie secure)] }

/-! ## Sessions -/

/-- The OpenID Connect providers to offer, as `/session` and `/health` report them: the name, the
    label for the button, and the path that starts a sign-in. Nothing else of the configuration —
    the issuer and the client id are the provider's business and the operator's. -/
def oidcProvidersJson (c : Config) : Json :=
  Json.arr (c.oidcProviders.map fun p => Json.mkObj [
    ("name", Json.str p.name), ("label", Json.str p.label), ("loginPath", Json.str p.loginPath)])

/-- The current authenticated actor, or `401`. -/
def meH (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | some a => ok (toJson a)
  | none => fail (.unauthorized "not authenticated")

/-- Who you are and how you could sign in, in one answer.

    A page load needs both and used to ask twice — `/me` for the actor and `/health` for which
    sign-in methods exist — which is two of the six connections a browser will open to one origin,
    spent on 137 bytes. They are one question ("what should the account corner of the bar show?")
    and this answers it.

    Unlike `/me` it succeeds when nobody is signed in: `actor` is then `null`, which is an answer
    rather than an error, and the sign-in buttons are precisely what an anonymous reader needs.
    That is also why it stays reachable on a private instance — it is what the sign-in screen of a
    private instance is drawn from, so gating it would leave nothing to sign in with.

    `private` and `canRead` are what the frontend picks between three screens with: the application
    itself, a sign-in prompt, and "your account has no access here", which is a different message
    with a different remedy from the other two. -/
def sessionH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  ok (Json.mkObj [
    ("actor", match req.actor with | some a => toJson a | none => Json.null),
    ("centralPasswordEnabled", Json.bool ctx.config.centralPassword.isSome),
    ("oidcProviders", oidcProvidersJson ctx.config),
    ("googleEnabled", Json.bool ctx.config.googleConfigured),
    ("githubEnabled", Json.bool ctx.config.githubConfigured),
    ("private", Json.bool ctx.config.privateMode),
    ("canRead", Json.bool (ctx.mayRead req.actor))])

/-- Destroy the current session. -/
def logoutH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let secure := ctx.config.secureCookies
  match req.sessionToken secure with
  | some tok => ctx.dbM (Db.deleteSession · tok)
  | none => pure ()
  pure { status := .ok, body := Json.mkObj [("ok", true)],
         headers := #[("Set-Cookie", clearCookie secure)] }

/-- Body of a development login request. -/
private structure DevLogin where
  email : String
  displayName : Option String := none

private instance : FromJson DevLogin where
  fromJson? j := do pure {
    email := ← jsonField? j "email"
    displayName := ← jsonFieldOpt? j "displayName" }

/-- Development-only email login, gated by `ISSUES_DEV_LOGIN` / `auth.devLogin`. -/
def devLoginH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  unless ctx.config.devLogin do
    fail (.forbidden "development login is disabled")
  let input ← parseBody DevLogin req.body
  let actor ← ctx.dbM (fun db => do
    let a ← match ← Db.getActorByEmail db input.email with
      | some a => pure a
      | none => Db.createActor db { email := input.email, displayName := input.displayName.getD input.email }
    if ctx.config.adminEmails.contains a.email && !a.admin then
      Db.setActorAdmin db a.id true
      pure { a with admin := true }
    else pure a)
  let token ← liftIO randomToken
  ctx.dbM (fun db => Db.createSession db token actor.id sessionTtl)
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  -- The session travels in the cookie only: an `HttpOnly` cookie is out of reach of the page's
  -- scripts, and a copy in the body would not be.
  pure { status := .ok, body := Json.mkObj [("actor", toJson actor)],
         headers := #[("Set-Cookie", sessionCookie token secure)] }

/-- Body of a password login request. -/
private structure PasswordLogin where
  email : String
  password : String

private instance : FromJson PasswordLogin where
  fromJson? j := do pure {
    email := ← jsonField? j "email"
    password := ← jsonField? j "password" }

/-- Central password login, gated by `ISSUES_CENTRAL_PASSWORD`. -/
def passwordLoginH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let some centralPassword := ctx.config.centralPassword
    | fail (.forbidden "password login is disabled")
  let input ← parseBody PasswordLogin req.body
  if input.password != centralPassword then
    fail (.unauthorized "invalid password")
  let actor ← ctx.dbM (fun db => do
    let a ← match ← Db.getActorByEmail db input.email with
      | some a => pure a
      | none => Db.createActor db { email := input.email, displayName := input.email }
    if ctx.config.adminEmails.contains a.email && !a.admin then
      Db.setActorAdmin db a.id true
      pure { a with admin := true }
    else pure a)
  let token ← liftIO randomToken
  ctx.dbM (fun db => Db.createSession db token actor.id sessionTtl)
  let secure := ctx.config.publicBaseUrl.startsWith "https"
  -- The session travels in the cookie only: an `HttpOnly` cookie is out of reach of the page's
  -- scripts, and a copy in the body would not be.
  pure { status := .ok, body := Json.mkObj [("actor", toJson actor)],
         headers := #[("Set-Cookie", sessionCookie token secure)] }

/-- Resolve the actor from a session cookie. -/
private def resolveBySession (ctx : AppContext) (req : Req) : IO Req := do
  match req.sessionToken ctx.config.secureCookies with
  | none => pure req
  -- On a reader: this runs before *every* request a browser makes, so putting it on the write
  -- connection meant the whole server took that lock several times per page load merely to find
  -- out who was asking. `sessionActor` only reads.
  | some tok =>
    let actor ← ctx.withRead (Db.sessionActor · tok)
    pure { req with actor, bySession := actor.isSome }

/-- Resolve the actor for a request. An `Authorization: Bearer <token>` header (used by bots)
    takes precedence; the presented secret is hashed and looked up, never compared in plaintext.
    Absent or unrecognised, we fall back to the session cookie. -/
def resolveActor (ctx : AppContext) (req : Req) : IO Req := do
  match req.header "authorization" with
  | some raw =>
    let raw := raw.trimAscii.toString
    if raw.startsWith "Bearer " then
      let secret := (raw.drop 7).trimAscii.toString
      match ← ctx.withDb (Db.actorForTokenHash · (Crypto.sha256Hex secret)) with
      | some a => pure { req with actor := some a }
      | none => resolveBySession ctx req
    else resolveBySession ctx req
  | none => resolveBySession ctx req

end Taxis.Server
