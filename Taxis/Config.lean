import Taxis.Toml
import Std.Data.HashMap
import Taxis.Http.ClientAddr
import Taxis.Http.Guard

/-!
# Runtime configuration

Settings come from three places, each falling back to the next and finally to the field defaults:

1. environment variables (`ISSUES_PORT`, …),
2. a `.env` file in the working directory,
3. a TOML configuration file — `config.toml` in the working directory, or whatever `--config`
   names.

Environment variables stay on top because that is what a container passes, and because a
deployment that already sets them keeps working untouched. The TOML file is where a setting that
has structure belongs: file stores are an array of tables there (`[[filestores]]`) instead of a
JSON document squeezed into `ISSUES_FILESTORES`.

Anything the file gets wrong stops startup — a mistyped port that silently stayed 8080, or a
credential that silently stayed unset, costs far more to work out later than a refusal to boot.
Keys the server does not know are reported rather than fatal, since an unknown key is as often a
setting from a newer version as it is a typo.
-/

open Lean

namespace Taxis

/-- An OpenID Connect provider people may sign in with: one `[[auth.oidc]]` table (or entry of the
    `ISSUES_OIDC` JSON array), or the provider `[auth.google]` stands for. -/
structure OidcProvider where
  /-- Short name, in the routes: `/auth/oidc/<name>/login` and `/auth/oidc/<name>/callback`.
      Lower-case letters, digits, `-` and `_`. -/
  name : String
  /-- What the sign-in button says after "Sign in with". -/
  label : String
  /-- The issuer identifier, exactly as the provider's discovery document and ID tokens spell it. -/
  issuer : String
  clientId : String
  /-- `none` for a public client, which authenticates with PKCE alone. -/
  clientSecret : Option String := none
  scopes : Array String := #["openid", "email", "profile"]
  /-- Whether a first sign-in may attach to an existing actor whose email matches the provider's
      *verified* email (`email_verified: true`). Off, a first sign-in whose email already belongs to
      an actor is refused rather than given a second actor, which `actors.email` could not hold
      anyway. -/
  linkVerifiedEmail : Bool := false
  /-- A `prompt` to send to the authorization endpoint, e.g. `select_account`. -/
  prompt : Option String := none
  /-- Set on the provider `[auth.google]` is turned into, whose redirect URI stays
      `<baseUrl>/auth/google/callback` so that existing Google client registrations keep working. -/
  legacyGoogle : Bool := false
deriving Inhabited, Repr

/-- Google's issuer. -/
def googleIssuer : String := "https://accounts.google.com"

/-- The path of a provider's redirect URI, below the base URL. -/
def OidcProvider.callbackPath (p : OidcProvider) : String :=
  if p.legacyGoogle then "/auth/google/callback" else s!"/auth/oidc/{p.name}/callback"

/-- The path that starts a sign-in with this provider. -/
def OidcProvider.loginPath (p : OidcProvider) : String :=
  if p.legacyGoogle then "/auth/google/login" else s!"/auth/oidc/{p.name}/login"

/-- Runtime configuration. -/
structure Config where
  port : UInt16 := 8080
  /-- IPv4 address the server binds to. -/
  host : String := "127.0.0.1"
  dbPath : System.FilePath := "issues.sqlite"
  frontendDir : System.FilePath := "frontend/dist"
  /-- Public base URL the server is reachable at (used to build the OAuth redirect URI). -/
  publicBaseUrl : String := "http://localhost:8080"
  /-- OpenID Connect providers, `[[auth.oidc]]`, with `[auth.google]` folded in as one more. -/
  oidcProviders : Array OidcProvider := #[]
  /-- GitHub OAuth App credentials, for "Sign in with GitHub". Distinct from `githubToken` below,
      which is a personal-access token used for GitHub *API calls*, not login. -/
  githubClientId : Option String := none
  githubClientSecret : Option String := none
  /-- Whether a GitHub sign-in whose verified email matches an existing actor (ignoring case) may
      link to that actor, as `linkVerifiedEmail` does for an OpenID Connect provider. Off, such a
      sign-in is refused and the person links GitHub some other way. -/
  githubLinkVerifiedEmail : Bool := false
  /-- Personal-access token used for GitHub API calls by import/check plugins. -/
  githubToken : Option String := none
  /-- Interval in seconds for the background check sweeper; `0` disables it. -/
  checkIntervalSeconds : Nat := 0
  /-- How long a repository's resolved dependencies stay cached, in seconds. Building the
      repository graph reads package manifests over the network, so it is cached rather than
      recomputed per request; `0` disables caching. -/
  repoDepsTtlSeconds : Nat := 3600
  /-- Emails that are automatically granted admin on login (bootstrap). -/
  adminEmails : List String := []
  /-- Enables `POST /api/auth/dev-login`. Development only. -/
  devLogin : Bool := false
  /-- Private mode: the whole instance needs a session, reads included. Off, only writes do.

      Named `privateMode` rather than `private` because the latter is a Lean keyword; the setting
      is spelled `auth.private`. -/
  privateMode : Bool := false
  /-- Groups whose members may read a private instance, by name. Empty means every authenticated
      actor may read. Resolved to ids at startup (`AppContext.create`), which also creates a group
      that does not exist yet — see `AppContext.readGroupIds`. Has no effect unless `privateMode`
      is set. -/
  readGroups : List String := []
  /-- File stores for `file` artifacts, as a JSON array — either the `ISSUES_FILESTORES` document
      or the `[[filestores]]` tables. It carries store credentials, so `main` consumes it
      (`Plugins.configureFileStores`) and blanks it before the config enters the request-serving
      context, and `Config.load` keeps it out of `currentConfig` entirely — do not read it after
      startup. -/
  fileStores : Option Json := none
  /-- Reverse proxies whose `X-Forwarded-For` is believed, as addresses or ranges. Empty — the
      default — means the header is never read, as a client can send one of its own; behind a
      proxy that leaves every request looking like it came from the proxy, so limits that count
      per client (starting a sign-in) count all of them together. See `Http.clientAddr`. -/
  trustedProxies : Array Http.IpRange := #[]
  /-- Hosts and address ranges a check may fetch from although they are not on the public
      internet — loopback, private networks, link-local and the like, which checks are otherwise
      refused (`Http.guardedRequest`). For status endpoints that are meant to be internal. Empty
      by default. -/
  checksAllowInternal : Array Http.AllowEntry := #[]
  /-- Log every incoming request to stderr (enabled with `--verbose`). -/
  verbose : Bool := false
deriving Inhabited

/-- Whether the tracker is served over https, which is what decides whether its cookies are
    `Secure` and carry the `__Host-` prefix. -/
def Config.secureCookies (c : Config) : Bool :=
  c.publicBaseUrl.startsWith "https"

/-- Whether GitHub sign-in is actually usable.

    A client id without its secret is a sign-in method only in the sense that there is a button:
    the consent screen appears, and the token exchange that follows it fails with "GitHub OAuth is
    not configured". Asking for the pair is what keeps "configured" meaning the same thing to the
    startup guard, to the sign-in buttons the frontend draws from `/api/session`, and to the
    handler that has to finish the job. -/
def Config.githubConfigured (c : Config) : Bool :=
  c.githubClientId.isSome && c.githubClientSecret.isSome

/-- Whether `email` is one of the `adminEmails`, ignoring ASCII case: sign-in providers do not
    keep the case an address was written in, as the configuration does not either. -/
def Config.isAdminEmail (c : Config) (email : String) : Bool :=
  c.adminEmails.any (·.toLower == email.toLower)

/-- The configured OpenID Connect provider named `name`. -/
def Config.oidcProvider? (c : Config) (name : String) : Option OidcProvider :=
  c.oidcProviders.find? (·.name == name)

/-- Whether Google sign-in is offered, through `[auth.google]` or an `[[auth.oidc]]` entry for
    Google's issuer. Kept for `/session`'s `googleEnabled`. -/
def Config.googleConfigured (c : Config) : Bool :=
  c.oidcProviders.any (·.issuer == googleIssuer)

/-- The configuration this process started with.

    Handlers read their configuration off `AppContext`, which is threaded through them. The GitHub
    plugins are not: `githubHeaders` and `fetchGithubIssues` are plain `IO`, reached from the check
    engine and the importer with no context in hand, so they read the token from here. They used
    to read `ISSUES_GITHUB_TOKEN` from the environment themselves, which stopped being the whole
    story once a token could also come from the configuration file. -/
initialize configRef : IO.Ref Config ← IO.mkRef {}

/-- The configuration this process started with. See `configRef`. -/
def currentConfig : IO Config := configRef.get

/-- Publish the configuration for the code that cannot be handed one. `Config.load` does this, and
    `main` does it again after the settings it owns (`--verbose`, blanking the file stores). -/
def setCurrentConfig (c : Config) : IO Unit := configRef.set c

/-! ### `.env` -/

private def stripQuotes (s : String) : String :=
  match s.toList with
  | q :: _ =>
    if (q == '"' || q == '\'') && s.length ≥ 2 && s.toList.getLast? == some q then
      String.ofList ((s.toList.drop 1).dropLast)
    else s
  | [] => s

/-- Drop a trailing ` # comment` from a `.env` value. Only a `#` that follows whitespace starts one,
    so a `#` inside a value (`hunter#2`) survives, and one inside quotes is left alone entirely.

    This used to be tolerated by accident rather than handled: a value that came out as
    `9391 # the port` failed to parse and silently fell back to its default. Now that a setting
    which does not parse stops startup, the comment has to actually come off. -/
private def stripComment (v : String) : String := Id.run do
  let quote := match v.toList with
    | q :: _ => if q == '"' || q == '\'' then some q else none
    | [] => none
  let mut out := ""
  let mut inQuote := quote.isSome
  let mut prev : Option Char := none
  for c in v.toList do
    if inQuote then
      out := out.push c
      -- The opening quote is `prev = none`, so it cannot close the string it opens.
      if some c == quote && prev.isSome then inQuote := false
    else if c == '#' && (prev == some ' ' || prev == some '\t') then
      break
    else
      out := out.push c
    prev := some c
  return out.trimAscii.toString

/-- Parse the contents of a `.env` file into key/value pairs. Supports `#` comments (whole-line and
    trailing), an optional `export ` prefix, and single/double-quoted values. -/
private def parseDotenv (content : String) : Std.HashMap String String := Id.run do
  let mut m : Std.HashMap String String := {}
  for rawLine in content.splitOn "\n" do
    let line := rawLine.trimAscii.toString
    if line.isEmpty || line.startsWith "#" then continue
    let line := if line.startsWith "export " then (line.drop 7).toString else line
    match line.splitOn "=" with
    | key :: rest@(_ :: _) =>
      let value := stripComment ("=".intercalate rest).trimAscii.toString
      m := m.insert key.trimAscii.toString (stripQuotes value)
    | _ => pure ()
  return m

/-- Load a `.env` file from the working directory if present, so configuration can be placed
    there instead of exported into the shell. Real environment variables take precedence. -/
def loadDotenv (path : System.FilePath := ".env") : IO (Std.HashMap String String) := do
  if ← path.pathExists then return parseDotenv (← IO.FS.readFile path) else return {}

/-! ### Reading a setting -/

/-- The value at a dotted path of the configuration file. -/
private def tomlAt? (j : Json) : List String → Option Json
  | [] => some j
  | k :: ks => (j.getObjVal? k).toOption.bind (tomlAt? · ks)

private def dotted (path : List String) : String := ".".intercalate path

/-- The places a setting is looked for, in precedence order. -/
private structure Sources where
  dotenv : Std.HashMap String String
  toml : Json
  /-- What to call the configuration file in error messages. -/
  tomlName : String

/-- A blank value counts as unset, so `ISSUES_GOOGLE_CLIENT_ID=` disables Google OAuth rather than
    configuring it with an empty id. This also matters under Docker Compose, which always sets the
    variable in the container (to `""` when the host hasn't defined it). -/
private def nonEmpty (v : String) : Option String := if v.trimAscii.isEmpty then none else some v

private def Sources.envValue (s : Sources) (key : String) : IO (Option String) := do
  match (← IO.getEnv key).bind nonEmpty with
  | some v => return some v
  | none => return s.dotenv[key]?.bind nonEmpty

/-- `got` is a description rather than the value itself, because the value is not always worth
    printing back: a TOML float renders through `Json.compress` as the integer it is not, so
    `port = 8080.0` would be refused with the baffling "must be a whole number, but is 8080". -/
private def Sources.bad (s : Sources) (path : List String) (want got : String) : IO α :=
  throw <| IO.userError s!"{s.tomlName}: '{dotted path}' must be {want}, but is {got}"

private def Sources.str (s : Sources) (env : String) (path : List String) : IO (Option String) := do
  if let some v ← s.envValue env then return some v
  match tomlAt? s.toml path with
  | none => return none
  | some (.str v) => return nonEmpty v
  | some v => s.bad path "a string" v.compress

/-- Whether a setting is given at all, whatever its value. For settings that are no longer read. -/
private def Sources.present (s : Sources) (env : String) (path : List String) : IO Bool := do
  return (← s.envValue env).isSome || (tomlAt? s.toml path).isSome

private def Sources.nat (s : Sources) (env : String) (path : List String) : IO (Option Nat) := do
  if let some v ← s.envValue env then
    -- Trimmed, like every other reader: a `.env` line is whatever was left of `KEY=` after its
    -- comment was stripped, and refusing to start over a stray space would be absurd.
    match v.trimAscii.toString.toNat? with
    | some n => return some n
    | none => throw <| IO.userError s!"{env}: must be a whole number, but is '{v}'"
  match tomlAt? s.toml path with
  | none => return none
  | some v => match v.getNat? with
    | .ok n => return some n
    | .error _ =>
      s.bad path "a whole number" <| match v with
        | .num ⟨_, exponent⟩ => if exponent > 0 then "a decimal" else v.compress
        | _ => v.compress

private def Sources.bool (s : Sources) (env : String) (path : List String) : IO (Option Bool) := do
  if let some v ← s.envValue env then
    -- An environment variable is only ever a string, and the documented spelling of "on" is
    -- `ISSUES_DEV_LOGIN=1` — anything set at all means on, bar the handful of ways people write
    -- off, which would otherwise read as a very confusing yes.
    return some !(["0", "false", "no", "off"].contains v.trimAscii.toString.toLower)
  match tomlAt? s.toml path with
  | none => return none
  | some (.bool b) => return some b
  | some v => s.bad path "true or false" v.compress

private def Sources.strings (s : Sources) (env : String) (path : List String) :
    IO (Option (List String)) := do
  -- Blanks are dropped and entries trimmed, whichever notation they arrive in. `[""]` is what a
  -- template with an unfilled variable leaves behind, and an empty admin email is not inert: it
  -- would match an actor created with an empty email and make it an administrator.
  let clean (vs : List String) : List String :=
    vs.map (·.trimAscii.toString) |>.filter (!·.isEmpty)
  let split (v : String) : List String := clean (v.splitOn ",")
  if let some v ← s.envValue env then return some (split v)
  match tomlAt? s.toml path with
  | none => return none
  | some (.arr xs) => return some (clean (← xs.toList.mapM fun
      | .str v => pure v
      | v => s.bad path "an array of strings" v.compress))
  -- A comma-separated string is what the environment variable holds; accepting it here too means
  -- one less thing to rewrite when a `.env` moves into the configuration file.
  | some (.str v) => return some (split v)
  | some v => s.bad path "an array of strings" v.compress

/-- Whether a list setting was written with entries, all of which were blank — the state `strings`
    cleans away to nothing.

    For `adminEmails` dropping them is protective, and `[""]` becoming `[]` grants nobody admin.
    For a setting where an empty list means *no restriction* the same cleanup inverts: `[""]` — what
    a template with an unfilled variable leaves behind — silently becomes "no groups named", which
    for `auth.readGroups` is the difference between a tracker restricted to one group and one that
    any stranger who can complete a Google sign-in may read. So the caller is given the means to
    tell those two apart rather than being handed the same `[]` for both. -/
private def Sources.blankOnly (s : Sources) (env : String) (path : List String) : IO Bool := do
  let written : Option (List String) ←
    if let some v ← s.envValue env then pure (some (v.splitOn ","))
    else match tomlAt? s.toml path with
      | none => pure none
      | some (.arr xs) => pure (some (xs.toList.map fun | .str v => v | v => v.compress))
      | some (.str v) => pure (some (v.splitOn ","))
      | some _ => pure none
  match written with
  | none => return false
  | some vs => return !vs.isEmpty && vs.all (·.trimAscii.isEmpty)

/-- The file stores: a JSON array from the environment, an array of `[[filestores]]` tables from
    the configuration file. Either way what comes out is a JSON array, which is what the file-store
    backends take. -/
private def Sources.fileStores (s : Sources) : IO (Option Json) := do
  match ← s.envValue "ISSUES_FILESTORES" with
  | some raw =>
    match Json.parse raw with
    | .ok (.arr xs) => return some (.arr xs)
    | .ok v => throw <| IO.userError s!"ISSUES_FILESTORES: must be a JSON array, but is {v.compress}"
    | .error e => throw <| IO.userError s!"ISSUES_FILESTORES: is not valid JSON: {e}"
  | none =>
    match tomlAt? s.toml ["filestores"] with
    | none => return none
    | some (.arr xs) => return some (.arr xs)
    | some v => s.bad ["filestores"] "a list of [[filestores]] tables" v.compress

/-- Keys an `[[auth.oidc]]` table may hold. -/
private def oidcKeys : List String :=
  ["name", "label", "issuer", "clientId", "clientSecret", "scopes", "linkVerifiedEmail", "prompt"]

private def validOidcName (n : String) : Bool :=
  !n.isEmpty && n.all fun c => (c.isLower || c.isDigit || c == '-' || c == '_')

/-- Read one OpenID Connect provider entry. `where_` names it in error messages. -/
def OidcProvider.ofJson (where_ : String) (j : Json) : Except String OidcProvider := do
  let bad {α} (k want : String) : Except String α := throw s!"{where_}: '{k}' must be {want}"
  let .obj fields := j | throw s!"{where_}: must be a table"
  for (k, _) in fields.toArray do
    unless oidcKeys.contains k do
      throw s!"{where_}: '{k}' is not a provider setting (known: {", ".intercalate oidcKeys})"
  let str? (k : String) : Except String (Option String) :=
    match j.getObjVal? k with
    | .error _ => pure none
    | .ok (.str v) => pure (if v.trimAscii.isEmpty then none else some v.trimAscii.toString)
    | .ok _ => bad k "a string"
  let req (k : String) : Except String String := do
    match ← str? k with
    | some v => pure v
    | none => throw s!"{where_}: '{k}' is required"
  let name ← req "name"
  unless validOidcName name do
    throw s!"{where_}: name '{name}' may only hold lower-case letters, digits, '-' and '_'"
  let issuer ← req "issuer"
  unless issuer.startsWith "https://" || issuer.startsWith "http://localhost" ||
      issuer.startsWith "http://127.0.0.1" do
    throw s!"{where_}: issuer must be an https:// URL (plain http only for localhost)"
  let scopes ← match j.getObjVal? "scopes" with
    | .error _ => pure #["openid", "email", "profile"]
    | .ok (.arr xs) => xs.mapM fun | .str v => pure v | _ => bad "scopes" "an array of strings"
    | .ok (.str v) => pure ((v.splitOn " ").filter (!·.isEmpty)).toArray
    | .ok _ => bad "scopes" "an array of strings"
  let scopes := if scopes.contains "openid" then scopes else #["openid"] ++ scopes
  let linkVerifiedEmail ← match j.getObjVal? "linkVerifiedEmail" with
    | .error _ => pure false
    | .ok (.bool b) => pure b
    | .ok _ => bad "linkVerifiedEmail" "true or false"
  pure { name, issuer, scopes, linkVerifiedEmail
         label := (← str? "label").getD name
         clientId := ← req "clientId"
         clientSecret := ← str? "clientSecret"
         prompt := ← str? "prompt" }

/-- The OpenID Connect providers: `ISSUES_OIDC` (a JSON array) or `[[auth.oidc]]`, plus the
    provider `[auth.google]` (or `ISSUES_GOOGLE_CLIENT_ID`/`_SECRET`) stands for.

    `[auth.google]` is a deprecated spelling of a Google entry. It keeps its redirect URI
    (`/auth/google/callback`), so a deployment that upgrades changes nothing at Google, and it
    links a first sign-in to an existing actor by verified email, as the Google login it replaces
    did. -/
private def Sources.oidc (s : Sources) : IO (Array OidcProvider) := do
  let entries : Array (String × Json) ← match ← s.envValue "ISSUES_OIDC" with
    | some raw =>
      match Json.parse raw with
      | .ok (.arr xs) => pure (xs.mapIdx fun i x => (s!"ISSUES_OIDC[{i}]", x))
      | .ok v => throw <| IO.userError s!"ISSUES_OIDC: must be a JSON array, but is {v.compress}"
      | .error e => throw <| IO.userError s!"ISSUES_OIDC: is not valid JSON: {e}"
    | none =>
      match tomlAt? s.toml ["auth", "oidc"] with
      | none => pure #[]
      | some (.arr xs) => pure (xs.mapIdx fun i x => (s!"{s.tomlName}: auth.oidc[{i}]", x))
      | some v => s.bad ["auth", "oidc"] "a list of [[auth.oidc]] tables" v.compress
  let mut providers : Array OidcProvider := #[]
  for (where_, j) in entries do
    match OidcProvider.ofJson where_ j with
    | .ok p => providers := providers.push p
    | .error e => throw <| IO.userError e
  let googleId ← s.str "ISSUES_GOOGLE_CLIENT_ID" ["auth", "google", "clientId"]
  let googleSecret ← s.str "ISSUES_GOOGLE_CLIENT_SECRET" ["auth", "google", "clientSecret"]
  match googleId, googleSecret with
  | none, none => pure ()
  | some clientId, some clientSecret =>
    if providers.any (·.name == "google") then
      throw <| IO.userError
        "both [auth.google] and an [[auth.oidc]] entry named \"google\" are configured — \
         [auth.google] is the deprecated spelling of the same thing; keep one"
    providers := providers.push {
      name := "google", label := "Google", issuer := googleIssuer, clientId
      clientSecret := some clientSecret, linkVerifiedEmail := true
      prompt := some "select_account", legacyGoogle := true }
  | _, _ =>
    throw <| IO.userError
      "auth.google needs both clientId and clientSecret (ISSUES_GOOGLE_CLIENT_ID and \
       ISSUES_GOOGLE_CLIENT_SECRET); only one is set"
  for i in [0:providers.size] do
    for j in [i+1:providers.size] do
      if providers[i]!.name == providers[j]!.name then
        throw <| IO.userError s!"two OpenID Connect providers are named '{providers[i]!.name}'"
  return providers

/-! ### Loading -/

/-- Every setting the configuration file understands, as a dotted path. -/
private def knownKeys : List (List String) :=
  [["port"], ["host"], ["db"], ["frontendDir"], ["baseUrl"], ["verbose"], ["trustedProxies"],
   ["checkInterval"], ["checks", "allowInternal"], ["repoDepsTtl"], ["filestores"],
   ["auth", "password"], ["auth", "adminEmails"], ["auth", "devLogin"],
   ["auth", "private"], ["auth", "readGroups"],
   ["auth", "google", "clientId"], ["auth", "google", "clientSecret"], ["auth", "oidc"],
   ["auth", "github", "clientId"], ["auth", "github", "clientSecret"],
   ["auth", "github", "linkVerifiedEmail"],
   ["github", "token"]]

/-- Keys of the configuration file that are not settings. A mistyped key is otherwise
    indistinguishable from one that was never written, and only shows up much later as a feature
    that is mysteriously not configured. -/
private partial def unknownKeys (j : Json) (path : List String := []) : Array String :=
  match j with
  | .obj fields => fields.foldl (init := #[]) fun acc k v =>
      let p := path ++ [k]
      if knownKeys.contains p then acc
      else match v with
        | .obj _ => acc ++ unknownKeys v p
        | _ => acc.push (dotted p)
  | _ => #[]

/-- The outcome of reading the configuration: what to run with, where it was read from, and what
    startup should complain about. -/
structure Config.Loaded where
  config : Config
  /-- The configuration file that was read, if there was one. -/
  path : Option System.FilePath
  /-- Settings the file mentions that the server does not understand. -/
  unknown : Array String
  /-- Settings that are still accepted but no longer do anything, each with what to do instead. -/
  deprecated : Array String := #[]

/-- Read the configuration. `configPath` is a file the operator named (`--config`, `ISSUES_CONFIG`)
    and so has to exist; without one, `config.toml` is read if it happens to be there. -/
def Config.load (configPath : Option System.FilePath := none)
    (dotenvPath : System.FilePath := ".env") : IO Config.Loaded := do
  let dotenv ← loadDotenv dotenvPath
  let tomlPath := configPath.getD "config.toml"
  let read ← tomlPath.pathExists
  let toml ←
    if read then
      match ← Toml.load tomlPath with
      | .ok j => pure j
      | .error e => throw <| IO.userError e
    else if configPath.isSome then
      throw <| IO.userError s!"{tomlPath}: no such configuration file"
    else pure (Json.mkObj [])
  let s : Sources := { dotenv, toml, tomlName := tomlPath.toString }
  let port ← match ← s.nat "ISSUES_PORT" ["port"] with
    | none => pure (8080 : UInt16)
    | some n =>
      if n == 0 || n > 65535 then
        throw <| IO.userError s!"port must be between 1 and 65535, but is {n}"
      else pure n.toUInt16
  let config : Config := {
    port
    host := (← s.str "ISSUES_HOST" ["host"]).getD "127.0.0.1"
    dbPath := (← s.str "ISSUES_DB" ["db"]).getD "issues.sqlite"
    frontendDir := (← s.str "ISSUES_FRONTEND_DIR" ["frontendDir"]).getD "frontend/dist"
    publicBaseUrl := (← s.str "ISSUES_BASE_URL" ["baseUrl"]).getD s!"http://localhost:{port}"
    oidcProviders := ← s.oidc
    githubClientId := ← s.str "ISSUES_GITHUB_CLIENT_ID" ["auth", "github", "clientId"]
    githubClientSecret := ← s.str "ISSUES_GITHUB_CLIENT_SECRET" ["auth", "github", "clientSecret"]
    githubLinkVerifiedEmail :=
      (← s.bool "ISSUES_GITHUB_LINK_VERIFIED_EMAIL" ["auth", "github", "linkVerifiedEmail"]).getD false
    githubToken := ← s.str "ISSUES_GITHUB_TOKEN" ["github", "token"]
    checkIntervalSeconds := (← s.nat "ISSUES_CHECK_INTERVAL" ["checkInterval"]).getD 0
    repoDepsTtlSeconds := (← s.nat "ISSUES_REPO_DEPS_TTL" ["repoDepsTtl"]).getD 3600
    adminEmails := (← s.strings "ISSUES_ADMIN_EMAILS" ["auth", "adminEmails"]).getD []
    devLogin := (← s.bool "ISSUES_DEV_LOGIN" ["auth", "devLogin"]).getD false
    privateMode := (← s.bool "ISSUES_PRIVATE" ["auth", "private"]).getD false
    readGroups := (← s.strings "ISSUES_READ_GROUPS" ["auth", "readGroups"]).getD []
    fileStores := ← s.fileStores
    trustedProxies := ← ((← s.strings "ISSUES_TRUSTED_PROXIES" ["trustedProxies"]).getD []).toArray.mapM
      fun r => match Http.IpRange.parse? r with
        | some range => pure range
        | none => throw <| IO.userError
            s!"trustedProxies: '{r}' is not an IP address or range (like 10.0.0.0/8 or ::1)"
    checksAllowInternal :=
      ← ((← s.strings "ISSUES_CHECKS_ALLOW_INTERNAL" ["checks", "allowInternal"]).getD []).toArray.mapM
        fun e => match Http.AllowEntry.parse? e with
          | some entry => pure entry
          | none => throw <| IO.userError
              s!"checks.allowInternal: '{e}' is not a host name, IP address or range"
    verbose := (← s.bool "ISSUES_VERBOSE" ["verbose"]).getD false }
  -- A private instance nobody can sign in to is not a locked tracker, it is a broken one: every
  -- route answers 401 and no route can ever change that. Refused here rather than discovered from
  -- the outside, in keeping with the rest of this file — a setting that cannot work stops startup.
  -- The *pair* for GitHub, not just the id (an OIDC entry without a client id does not load at
  -- all): half-configured OAuth is precisely what an operator setting this up is likely to have
  -- written, and it reaches the consent screen before failing, so it would satisfy a guard that
  -- only looked for an id while leaving the instance exactly as unreachable as no sign-in method
  -- at all.
  -- The shared password is no longer a sign-in method. A configuration that still sets it starts
  -- (with a warning), since the setting is now merely inert.
  let passwordSet ← s.present "ISSUES_CENTRAL_PASSWORD" ["auth", "password"]
  let deprecated := if passwordSet then
      #["auth.password (ISSUES_CENTRAL_PASSWORD) is no longer supported and is ignored — sign-in \
         goes through an [[auth.oidc]] provider or [auth.github]; remove the setting"]
    else #[]
  if config.privateMode && config.oidcProviders.isEmpty && !config.githubConfigured
      && !config.devLogin then
    let passwordNote := if passwordSet then " (auth.password is no longer a sign-in method)" else ""
    throw <| IO.userError
      s!"auth.private is set but no sign-in method is configured{passwordNote} — set an \
         [[auth.oidc]] provider, or auth.github.clientId *and* clientSecret, or \
         nobody (including you) will be able to reach this instance"
  -- `readGroups = []` is a deliberate "no group restriction" and stays legal. `readGroups = [""]`
  -- is an unfilled template variable that would quietly mean the same thing, on the one setting
  -- where "nothing named" opens the instance rather than closing it.
  if config.privateMode && (← s.blankOnly "ISSUES_READ_GROUPS" ["auth", "readGroups"]) then
    throw <| IO.userError
      "auth.readGroups names no group — it holds only blank entries, which would leave every \
       authenticated actor able to read this private instance. Name a group, or remove the \
       setting to allow that deliberately"
  -- Published without the file stores, so the guarantee their field documents — that no second
  -- plaintext copy of the credentials outlives startup — holds for every caller rather than
  -- depending on `main` remembering to republish a blanked config.
  setCurrentConfig { config with fileStores := none }
  return { config, path := if read then some tomlPath else none, unknown := unknownKeys toml,
           deprecated }

end Taxis
