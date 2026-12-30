import Taxis.Domain
import Taxis.Db.Connection
import Taxis.Repo.Ref
import Std.Data.HashMap

/-!
# Plugin registry

Artifact and check kinds are extensible. A plugin is a module that defines a handler and
registers it in an `initialize` block, so that merely importing the module makes the kind
available — adding a new artifact/check type is "add a module + import it", with no change to
the core. Handlers are looked up by their `kind` discriminator at request time.

The same mechanism carries the two halves of the repository dependency graph, split along the
axis that actually varies: a `RepoForge` knows how to read files out of repositories on one
*host*, and a `RepoDepsProvider` knows how to read dependencies out of the manifests of one
*ecosystem*. They compose — teaching the tracker about a new forge gives every ecosystem access
to it, and vice versa.
-/

open Lean

namespace Taxis.Plugins

/-- Describes one input field of an artifact payload or check config, so the frontend can render
    a proper form instead of asking for raw JSON. `type` is one of `string`, `number`, `boolean`,
    `text` (multi-line), or `markdown` (multi-line, with a rendered preview in the form and
    rendered markdown/LaTeX wherever the value is displayed). -/
structure FieldSpec where
  name : String
  label : String
  type : String := "string"
  required : Bool := false
  placeholder : Option String := none
  help : Option String := none
  /-- A credential: stored and used by the server, never sent back out. Checks returned by the API
      carry the names of the secret fields that hold a value (`configSecrets`) in place of the
      values, and an edit that leaves one out keeps the stored value (see `mergeSecretConfig`). -/
  secret : Bool := false
  /-- For a secret field: the other fields the stored value belongs with. An edit that changes any
      of them must supply the secret again, since the stored one was given for the old values
      (see `mergeSecretConfig`). -/
  boundTo : Array String := #[]
deriving Repr, Inhabited, ToJson

/-- Handler for one artifact `kind`: validates payloads and summarises them. Validation and
    rendering run in `IO` so a kind may consult runtime state — the `file` kind resolves its
    payload against the file stores configured at startup, and mints a fresh presigned link on
    every render. -/
structure ArtifactHandler where
  kind : String
  /-- Input fields the payload is built from (drives the frontend form). -/
  fields : Array FieldSpec := #[]
  /-- Validate a payload, returning a message on rejection. -/
  validate : Json → IO (Except String Unit) := fun _ => pure (.ok ())
  /-- How to present the artifact: a label and an optional link. Lets each kind render itself. -/
  render : Json → IO ArtifactDisplay := fun j => pure { label := j.compress }
  /-- The source repository this artifact names, if it names one. `none` by default, which is
      the honest answer for the kinds that have nothing to do with repositories.

      What it buys is that "which repository is this issue about?" is answerable without the core
      knowing any particular kind: a `PR#123` written in an issue's prose resolves against the
      repository named by the nearest artifact up the containment chain, whatever kind happens to
      carry it (see `Taxis.Repo.issueRepo?`). A new kind that points at a repository joins in by
      filling this in. -/
  repo? : Json → Option Repo.RepoRef := fun _ => none
  /-- Checked whenever a payload is attached to, or edited on, issue `issue` by `actor`, before it
      is written and under the same write lock: refuse it with a message, or record what it lays
      claim to. Accepts everything by default. -/
  claim : Db.Conn → IssueId → Option Actor → Json → IO (Except String Unit) :=
    fun _ _ _ _ => pure (.ok ())
  /-- How to present an artifact known to be attached to `issue`, with read access to the
      database — what the API returns. `render` by default; a kind whose link must depend on where
      the artifact is attached (the `file` kind) overrides this instead. -/
  renderOn : Db.Conn → IssueId → Json → IO ArtifactDisplay := fun _ _ j => render j

/-- Handler for one check `kind`: validates config and evaluates the check. -/
structure CheckHandler where
  kind : String
  /-- Input fields the config is built from (drives the frontend form). -/
  fields : Array FieldSpec := #[]
  /-- Validate the check configuration. -/
  validateConfig : Json → Except String Unit := fun _ => .ok ()
  /-- Evaluate the check against its config, the issue, and the issue's artifacts (with database
      access, for checks that need to look up other issues/comments), returning an outcome and an
      optional human-readable detail. -/
  evaluate : Db.Conn → Json → Issue → Array Artifact → IO (CheckStatus × Option String)

/-- One outgoing dependency edge derived from a repository's manifest. -/
structure RepoDep where
  /-- Canonical id (`Repo.RepoRef.canonical`) of the depended-on repository. -/
  target : String
  /-- The dependency's URL as the manifest wrote it. -/
  targetUrl : String
  /-- Short qualifier shown on the edge, e.g. the pinned revision. -/
  detail : Option String := none
deriving Repr, Inhabited, BEq

/-- Reads one file out of a repository, by path (e.g. `"lakefile.toml"`). `.ok none` means the
    file is absent, which is not an error — providers probe for the manifests they understand. -/
abbrev RepoFileReader := String → IO (Except String (Option String))

/-- Reads files out of repositories hosted on one forge. -/
structure RepoForge where
  /-- Hosts served by this forge, lowercased, e.g. `#["github.com"]`. -/
  hosts : Array String
  fetchFile : Repo.RepoRef → String → IO (Except String (Option String))

/-- Derives the outgoing dependency edges of a repository for one ecosystem, by reading its
    manifests through `reader` (which is memoised per repository, so probing is cheap).

    Returning `.ok none` means "not my ecosystem" — no manifest this provider understands is
    present, so it has no opinion, and other providers still get a turn. `.ok (some #[])` is the
    stronger claim that the repository *is* of this ecosystem and has no dependencies. -/
structure RepoDepsProvider where
  kind : String
  deps : Repo.RepoRef → RepoFileReader → IO (Except String (Option (Array RepoDep)))

/-- A configured file storage backend instance. Unlike artifact/check handlers — which are pure
    code, compiled in — a file store is code *plus operator configuration* (endpoint, bucket,
    credentials), so instances are built at startup from `ISSUES_FILESTORES` by the registered
    `FileStoreBackend` for their `kind`, and looked up by their configured `name`. Credentials
    stay inside the closures; they are never part of an artifact payload or API response. -/
structure FileStore where
  /-- Instance name, e.g. `"primary"` — what a `file` artifact's `store` field refers to. -/
  name : String
  /-- Backend kind that built this instance, e.g. `"s3"`. Purely informational. -/
  kind : String
  /-- A time-limited download URL for an object key. -/
  downloadUrl : (key : String) → IO (Except String String)
  /-- A time-limited upload URL for a new object, with the headers the client must send for the
      signature to hold (e.g. `Content-Type`). -/
  uploadUrl : (key contentType : String) → IO (Except String (String × Array (String × String)))

/-- Builds `FileStore` instances of one backend kind out of their JSON configuration. -/
structure FileStoreBackend where
  kind : String
  make : (name : String) → Json → Except String FileStore

initialize artifactRegistryRef : IO.Ref (Std.HashMap String ArtifactHandler) ← IO.mkRef {}
initialize checkRegistryRef : IO.Ref (Std.HashMap String CheckHandler) ← IO.mkRef {}
initialize repoForgeRegistryRef : IO.Ref (Array RepoForge) ← IO.mkRef #[]
initialize repoDepsRegistryRef : IO.Ref (Std.HashMap String RepoDepsProvider) ← IO.mkRef {}
initialize fileStoreBackendRegistryRef : IO.Ref (Std.HashMap String FileStoreBackend) ← IO.mkRef {}
initialize fileStoreRegistryRef : IO.Ref (Array FileStore) ← IO.mkRef #[]

/-- Register (or replace) an artifact handler. Typically called from a plugin `initialize`. -/
def registerArtifactHandler (h : ArtifactHandler) : IO Unit :=
  artifactRegistryRef.modify (·.insert h.kind h)

/-- Register (or replace) a check handler. Typically called from a plugin `initialize`. -/
def registerCheckHandler (h : CheckHandler) : IO Unit :=
  checkRegistryRef.modify (·.insert h.kind h)

def artifactHandler? (kind : String) : IO (Option ArtifactHandler) :=
  return (← artifactRegistryRef.get).get? kind

def checkHandler? (kind : String) : IO (Option CheckHandler) :=
  return (← checkRegistryRef.get).get? kind

/-- Whether `config` holds a value for field `name`: present, and neither `null` nor `""`. -/
private def hasValue (config : Json) (name : String) : Bool :=
  match config.getObjVal? name with
  | .ok .null | .ok (.str "") | .error _ => false
  | .ok _ => true

/-- A check as the API shows it: the stored record with every secret config field (`FieldSpec.secret`)
    removed, and a `configSecrets` array naming the secret fields that hold a value — so a client
    can say a credential is set without ever receiving it. A check whose kind has no registered
    handler shows no config at all, since nothing says which of its fields are secret. -/
def checkView (c : Check) : IO Json := do
  let (config, secrets) ← match ← checkHandler? c.kind with
    | none => pure (Json.mkObj [], #[])
    | some h =>
      let names := (h.fields.filter (·.secret)).map (·.name)
      let set := names.filter (hasValue c.config ·)
      let config := match c.config with
        | .obj m => Json.obj (names.foldl (fun m k => m.erase k) m)
        | j => j
      pure (config, set)
  pure ((toJson c).setObjVal! "config" config |>.setObjVal! "configSecrets" (toJson secrets))

/-- The config an edit of a check stores: `incoming`, except that a secret field it leaves out (or
    sends as `null`) keeps the value in `stored`, since a client never had that value to send back.
    A secret field sent as `""` is cleared. Other fields are taken from `incoming` as they are.

    A stored secret is kept only while the fields it is bound to (`FieldSpec.boundTo`) are
    unchanged: an edit that changes one of them and leaves the secret out is rejected, so a
    credential given for one endpoint is never sent to another one. -/
def mergeSecretConfig (h : CheckHandler) (stored incoming : Json) : Except String Json := do
  -- A missing, `null` or blank field counts as empty, so leaving one out is no change from blank.
  let norm (j : Json) (k : String) : String :=
    match j.getObjVal? k with
    | .ok (.str s) => s.trimAscii.toString
    | .ok .null | .error _ => ""
    | .ok v => v.compress
  let mut out := incoming
  for f in h.fields do
    unless f.secret do continue
    match incoming.getObjVal? f.name, stored.getObjVal? f.name with
    | .ok (.str ""), _ =>
      out := match out with | .obj m => .obj (m.erase f.name) | j => j
    | .ok .null, .ok v | .error _, .ok v =>
      if hasValue stored f.name then
        let changed := f.boundTo.filter (fun k => norm stored k != norm incoming k)
        unless changed.isEmpty do
          let names := ", ".intercalate (changed.toList.map fun k =>
            ((h.fields.find? (·.name == k)).map (·.label)).getD k)
          throw s!"'{f.label}' must be entered again when {names} changes; the stored value is \
            not kept for the new settings"
      if let .obj _ := out then out := out.setObjVal! f.name v
    | .ok .null, .error _ =>
      out := match out with | .obj m => .obj (m.erase f.name) | j => j
    | _, _ => pure ()
  return out

def artifactKinds : IO (Array String) :=
  return (← artifactRegistryRef.get).toList.map Prod.fst |>.toArray

def checkKinds : IO (Array String) :=
  return (← checkRegistryRef.get).toList.map Prod.fst |>.toArray

def allArtifactHandlers : IO (Array ArtifactHandler) :=
  return (← artifactRegistryRef.get).toList.map Prod.snd |>.toArray

def allCheckHandlers : IO (Array CheckHandler) :=
  return (← checkRegistryRef.get).toList.map Prod.snd |>.toArray

/-- Register a forge. Typically called from a plugin `initialize`. -/
def registerRepoForge (f : RepoForge) : IO Unit :=
  repoForgeRegistryRef.modify (·.push f)

/-- Register (or replace) a dependency provider. Typically called from a plugin `initialize`. -/
def registerRepoDepsProvider (p : RepoDepsProvider) : IO Unit :=
  repoDepsRegistryRef.modify (·.insert p.kind p)

/-- The forge serving `host`, if one is registered. -/
def repoForgeFor? (host : String) : IO (Option RepoForge) := do
  let lower := host.toLower
  return (← repoForgeRegistryRef.get).find? (·.hosts.contains lower)

def repoDepsProvider? (kind : String) : IO (Option RepoDepsProvider) :=
  return (← repoDepsRegistryRef.get).get? kind

/-- Every registered dependency provider, ordered by kind so that resolution — which takes the
    first provider to claim a repository — does not depend on hash-map iteration order. -/
def allRepoDepsProviders : IO (Array RepoDepsProvider) := do
  let ps := (← repoDepsRegistryRef.get).toList.map Prod.snd
  return (ps.mergeSort (fun a b => a.kind ≤ b.kind)).toArray

def repoDepsKinds : IO (Array String) := do
  return (← allRepoDepsProviders).map (·.kind)

/-- Register a file-store backend kind. Typically called from a plugin `initialize`. -/
def registerFileStoreBackend (b : FileStoreBackend) : IO Unit :=
  fileStoreBackendRegistryRef.modify (·.insert b.kind b)

def fileStoreBackend? (kind : String) : IO (Option FileStoreBackend) :=
  return (← fileStoreBackendRegistryRef.get).get? kind

/-- The configured file stores, in configuration order (the first is the frontend's default). -/
def allFileStores : IO (Array FileStore) :=
  fileStoreRegistryRef.get

def fileStore? (name : String) : IO (Option FileStore) :=
  return (← fileStoreRegistryRef.get).find? (·.name == name)

/-- Build and register the file stores described by `config`: an array of objects, each carrying a
    `name`, a backend `kind`, and that backend's own settings. It reaches here as JSON whether it
    was written as the `ISSUES_FILESTORES` document or as `[[filestores]]` tables in the
    configuration file — `Config` has already reduced both to the same array.

    Returns an error message per store that could not be built — startup logs them and carries on,
    so one bad store does not take the tracker down. -/
def configureFileStores (config : Json) : IO (Array String) := do
  let mut errors : Array String := #[]
  let some entries := config.getArr?.toOption
    | return #[s!"file stores must be a list of store objects, but are {config.compress}"]
  for entry in entries do
    let name := (entry.getObjValAs? String "name").toOption.getD ""
    let kind := (entry.getObjValAs? String "kind").toOption.getD ""
    if name.isEmpty || kind.isEmpty then
      errors := errors.push s!"file store entry missing \"name\" or \"kind\": {entry.compress}"
      continue
    if (← fileStore? name).isSome then
      errors := errors.push s!"duplicate file store name '{name}'"
      continue
    match ← fileStoreBackend? kind with
    | none => errors := errors.push s!"file store '{name}': unknown backend kind '{kind}'"
    | some backend =>
      match backend.make name entry with
      | .error e => errors := errors.push s!"file store '{name}': {e}"
      | .ok store => fileStoreRegistryRef.modify (·.push store)
  return errors

end Taxis.Plugins
