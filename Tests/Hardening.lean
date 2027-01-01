import Taxis

/-!
# Hardening tests

Checks for the server's resource and credential handling, kept out of `Tests.lean` so they compile
on their own. `hardeningChecks` is run by the test executable's `main`.
-/

open Lean Taxis Taxis.Db Taxis.Server

namespace Taxis.Tests

/-- A fresh context on a temporary database file. -/
def freshContext (name : String) (config : Config := {}) : IO AppContext := do
  let path : System.FilePath := s!"/tmp/issues-{name}-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  AppContext.create { config with dbPath := path }

/-- A local server that answers every request with `{"ok": true}` after `delayMs`. -/
structure SlowServer where
  delayMs : Nat

instance : Std.Http.Server.Handler SlowServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest h _ := fun _ => do
    Std.Async.sleep ⟨Int.ofNat h.delayMs⟩
    Std.Http.Response.ok.stream fun s => s.send (Std.Http.Chunk.ofByteArray "{\"ok\":true}".toUTF8)

/-- Start `handler` on an ephemeral local port; returns the server and its base URL. -/
def serveLocal [Std.Http.Server.Handler σ] (handler : σ) : IO (Std.Http.Server × String) := do
  let addr : Std.Net.SocketAddress := .v4 { addr := Std.Net.IPv4Addr.ofParts 127 0 0 1, port := 0 }
  let http ← (Std.Http.Server.serve addr handler).block
  let port := match http.localAddr with
    | some (.v4 a) => a.port
    | _ => 0
  pure (http, s!"http://127.0.0.1:{port}")

/-! ## Checks run outside the write mutex -/

def checkRunChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "check-run"
  let (http, base) ← serveLocal ({ delayMs := 1500 } : SlowServer)
  let issue ← ctx.withDb (createIssue · { title := "slow check" })
  let config := Json.mkObj [("url", Json.str s!"{base}/status.json"), ("path", "ok"), ("op", "truthy")]
  let chk ← ctx.withDb (createCheck · issue.id { kind := "json-endpoint", config })
  -- A run in flight against the slow endpoint…
  let running ← IO.asTask (runCheck ctx chk.id)
  IO.sleep 300
  -- …does not hold up a write made meanwhile.
  let _ ← ctx.withDb (createIssue · { title := "written while the check runs" })
  let writeWasNotBlocked := !(← IO.hasFinished running)
  let result ← IO.ofExcept running.get
  -- The outcome of a run whose check was edited meanwhile describes the old config: dropped.
  let edited ← IO.asTask (runCheck ctx chk.id)
  IO.sleep 300
  let _ ← ctx.withDb (updateCheckConfig · chk.id (config.setObjVal! "op" "exists"))
  let afterEdit ← IO.ofExcept edited.get
  -- The sweep goes the same way.
  let swept ← sweepChecks ctx
  let afterSweep ← ctx.withRead (getCheck · chk.id)
  http.shutdown.block
  pure [
    ("checks: a write is not held up by a check in flight", writeWasNotBlocked),
    ("checks: the run's outcome is written", result.map (·.status) == some .passing),
    ("checks: an outcome for a config edited meanwhile is dropped",
      afterEdit.map (·.status) == some .pending),
    ("checks: the sweep evaluates and writes", swept == 1 && afterSweep.map (·.status) == some .passing),
    ("checks: running a missing check finds nothing", (← runCheck ctx ⟨9999⟩).isNone)]

/-- A local server whose first answer is `{"ok": false}` after `firstDelayMs`, and every later one
    `{"ok": true}` after `delayMs`. Counts the requests it is answering at the same time. -/
structure SequencedServer where
  firstDelayMs : Nat
  delayMs : Nat
  served : IO.Ref Nat
  inFlight : IO.Ref Nat
  maxInFlight : IO.Ref Nat

instance : Std.Http.Server.Handler SequencedServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest h _ := fun _ => do
    let n ← h.served.modifyGet fun n => (n, n + 1)
    let now ← h.inFlight.modifyGet fun k => (k + 1, k + 1)
    h.maxInFlight.modify (max · now)
    Std.Async.sleep ⟨Int.ofNat (if n == 0 then h.firstDelayMs else h.delayMs)⟩
    h.inFlight.modify (· - 1)
    let body := if n == 0 then "{\"ok\":false}" else "{\"ok\":true}"
    Std.Http.Response.ok.stream fun s => s.send (Std.Http.Chunk.ofByteArray body.toUTF8)

def checkOrderingChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "check-ordering"
  let mk (firstDelayMs delayMs : Nat) : IO SequencedServer :=
    return { firstDelayMs, delayMs, served := ← IO.mkRef 0, inFlight := ← IO.mkRef 0,
             maxInFlight := ← IO.mkRef 0 }
  -- Two overlapping runs of one check: the first to start answers last, with an older result.
  let (http, base) ← serveLocal (← mk 1500 0)
  let issue ← ctx.withDb (createIssue · { title := "overlapping runs" })
  let config := Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "ok"), ("op", "truthy")]
  let chk ← ctx.withDb (createCheck · issue.id { kind := "json-endpoint", config })
  let older ← IO.asTask (runCheck ctx chk.id)
  IO.sleep 300
  let newer ← runCheck ctx chk.id
  let _ ← IO.ofExcept older.get
  let after ← ctx.withRead (getCheck · chk.id)
  http.shutdown.block
  -- Many runs at once open no more than `maxConcurrentCheckRuns` requests at a time.
  let slow ← mk 600 600
  let (http, base) ← serveLocal slow
  let config := Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "ok"), ("op", "exists")]
  let mut ids := #[]
  for _ in [0:maxConcurrentCheckRuns + 4] do
    ids := ids.push (← ctx.withDb (createCheck · issue.id { kind := "json-endpoint", config })).id
  -- On threads of their own, so the runs waiting for a slot leave the local server's workers free.
  let runs ← ids.mapM fun id => IO.asTask (runCheck ctx id) .dedicated
  for t in runs do let _ ← IO.ofExcept t.get
  let peak ← slow.maxInFlight.get
  let served ← slow.served.get
  http.shutdown.block
  pure [
    ("check results: the newer run's outcome is written", newer.map (·.status) == some .passing),
    ("check results: an older run finishing later does not overwrite it",
      after.map (·.status) == some .passing),
    ("check results: concurrent runs are capped",
      (served == maxConcurrentCheckRuns + 4 && peak ≤ maxConcurrentCheckRuns && peak > 1))]

/-! ## Check credentials are not returned -/

/-- A local server answering with the `Authorization` header it was sent, as `{"auth": …}`. -/
structure EchoAuthServer where
  unit : Unit := ()

instance : Std.Http.Server.Handler EchoAuthServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest _ req := fun _ => do
    let auth := ((Std.Http.Header.Name.ofString? "authorization").bind (req.line.headers.get? ·)
      |>.map toString).getD ""
    Std.Http.Response.ok.stream fun s =>
      s.send (Std.Http.Chunk.ofByteArray (Json.mkObj [("auth", Json.str auth)]).compress.toUTF8)

/-- A local server answering every request with a redirect to `target`. -/
structure RedirectServer where
  target : String

instance : Std.Http.Server.Handler RedirectServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest h _ := fun _ => do
    (Std.Http.Response.withStatus .found |>.header! "Location" h.target).stream fun _ => pure ()

/-- Call `dispatch` as `actor`, answering the response body (or the error's message). -/
def call (ctx : AppContext) (method : Std.Http.Method) (segments : List String) (actor : Option Actor)
    (body : Json := Json.mkObj []) : IO (Except ApiError Json) := do
  let req : Req := { method, segments, query := fun _ => none, body := body.compress, actor }
  pure ((← (dispatch ctx req).run).map (·.body))

/-- Whether `needle` occurs anywhere in `hay`. -/
def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

def checkCredentialChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "check-credentials"
  let (http, base) ← serveLocal ({} : EchoAuthServer)
  let a ← ctx.withDb (createActor · { email := "a@x.io", displayName := "A" })
  let issue ← ctx.withDb (createIssue · { title := "t" })
  let secret := "Bearer s3cr3t-value"
  let config := Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "auth"), ("op", "truthy"),
    ("authValue", Json.str secret)]
  let createdR ← call ctx .post ["issues", toString issue.id.val, "checks"] (some a)
    (Json.mkObj [("kind", "json-endpoint"), ("config", config)])
  let checkId := match createdR with
    | .ok j => (j.getObjValAs? Int "id").toOption.getD 0
    | .error _ => 0
  let listR ← call ctx .get ["issues", toString issue.id.val, "checks"] none
  let detailR ← call ctx .get ["issues", toString issue.id.val] none
  let mcpR ← call ctx .post ["mcp"] (some a) (Json.mkObj [("jsonrpc", "2.0"), ("id", 1),
    ("method", "tools/call"),
    ("params", Json.mkObj [("name", "taxis_get_issue"), ("arguments", Json.mkObj [("id", toJson issue.id)])])])
  let runR ← call ctx .post ["checks", toString checkId, "run"] (some a)
  let stored := fun () => do
    pure ((← ctx.withRead (getCheck · ⟨Int64.ofInt checkId⟩)).map (·.config) |>.getD .null)
  -- An edit that leaves the credential out keeps it; one that sends "" removes it.
  let editR ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "auth"),
      ("op", "truthy")])])
  let keptAfterEdit ← stored ()
  -- The stored credential belongs with its URL and header name: an edit changing either without
  -- giving it again is refused, and the stored value is left as it was.
  let movedR ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", Json.mkObj [("url", Json.str s!"{base}/other.json"), ("path", "auth"),
      ("op", "truthy")])])
  let afterMoved ← stored ()
  let renamedR ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "auth"),
      ("op", "truthy"), ("authHeader", "X-Other")])])
  -- With the credential given again the same change goes through.
  let movedWithR ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", Json.mkObj [("url", Json.str s!"{base}/other.json"), ("path", "auth"),
      ("op", "truthy"), ("authValue", Json.str "Bearer n3w")])])
  let afterMovedWith ← stored ()
  let _ ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", Json.mkObj [("url", Json.str s!"{base}/s.json"), ("path", "auth"),
      ("op", "truthy"), ("authValue", Json.str secret)])])
  let kept ← stored ()
  -- A request carrying the credential does not follow a redirect; one without it does.
  let (redirHttp, redirBase) ← serveLocal ({ target := s!"{base}/s.json" } : RedirectServer)
  let evalVia (cfg : Json) : IO (CheckStatus × Option String) :=
    ctx.withRead (Plugins.jsonEndpointEvaluate · cfg issue #[])
  let viaRedirect := Json.mkObj [("url", Json.str s!"{redirBase}/r.json"), ("path", "auth"), ("op", "exists")]
  let redirWith ← evalVia (viaRedirect.setObjVal! "authValue" (Json.str secret))
  let redirWithout ← evalVia viaRedirect
  redirHttp.shutdown.block
  let clearR ← call ctx .patch ["checks", toString checkId] (some a)
    (Json.mkObj [("config", (kept.setObjVal! "authValue" (Json.str "")))])
  let afterClear ← stored ()
  http.shutdown.block
  let leaks (r : Except ApiError Json) := match r with
    | .ok j => mentions j.compress "s3cr3t"
    | .error e => mentions e.message "s3cr3t"
  let names (r : Except ApiError Json) := match r with
    | .ok j => (j.getObjValAs? (Array String) "configSecrets").toOption
    | .error _ => none
  pure [
    ("check credentials: the created check does not carry the credential",
      createdR matches .ok _ && !leaks createdR),
    ("check credentials: and says one is stored", names createdR == some #["authValue"]),
    ("check credentials: the check list does not carry it", listR matches .ok _ && !leaks listR),
    ("check credentials: the issue detail does not carry it", detailR matches .ok _ && !leaks detailR),
    ("check credentials: the MCP issue tool does not carry it", mcpR matches .ok _ && !leaks mcpR),
    ("check credentials: the check still sends it",
      match runR with
      | .ok j => (j.getObjValAs? String "status").toOption == some "passing" && !leaks runR
      | .error _ => false),
    ("check credentials: plugin fields mark it secret",
      match ← call ctx .get ["plugins"] none with
      | .ok j => mentions j.compress "\"name\":\"authValue\"" && mentions j.compress "\"secret\":true"
      | .error _ => false),
    ("check credentials: an edit leaving it out keeps it",
      editR matches .ok _ && !leaks editR && (keptAfterEdit.getObjValAs? String "authValue").toOption == some secret),
    ("check credentials: an edit changing the URL without it is refused",
      (match movedR with | .error e => mentions e.message "must be entered again" | .ok _ => false)
        && (afterMoved.getObjValAs? String "url").toOption == some s!"{base}/s.json"),
    ("check credentials: an edit changing the header name without it is refused",
      renamedR matches .error _),
    ("check credentials: an edit changing the URL with a new one stores it",
      movedWithR matches .ok _ && (afterMovedWith.getObjValAs? String "authValue").toOption == some "Bearer n3w"),
    ("check credentials: a request carrying it follows no redirect",
      redirWith.1 == .error && (redirWith.2.getD "").startsWith "fetch failed: HTTP 302"),
    ("check credentials: a request without it follows redirects", redirWithout.1 == .passing),
    ("check credentials: curl is told not to follow redirects only then",
      !mentions (Http.curlConfig "GET" "https://x.test" (limits := { noRedirects := true })) "location\n"
        && mentions (Http.curlConfig "GET" "https://x.test") "location\n"),
    ("check credentials: an edit sending it empty removes it",
      clearR matches .ok _ && (afterClear.getObjVal? "authValue").toOption.isNone
        && names clearR == some #[])]

/-! ## File artifacts name only keys this server issued, on their own issue -/

def fileArtifactChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "file-artifacts"
  let errs ← Plugins.configureFileStores (Json.arr #[Json.mkObj [("name", "hstore"), ("kind", "s3"),
    ("endpoint", "https://s3.example.com"), ("region", "r"), ("bucket", "b"), ("accessKey", "ak"),
    ("secretKey", "sk")]])
  let a ← ctx.withDb (createActor · { email := "a@x.io", displayName := "A" })
  let b ← ctx.withDb (createActor · { email := "b@x.io", displayName := "B" })
  let i1 ← ctx.withDb (createIssue · { title := "one" })
  let i2 ← ctx.withDb (createIssue · { title := "two" })
  let mint (actor : Actor) (issue : Option IssueId) : IO String := do
    let body := Json.mkObj ([("filename", Json.str "r.pdf")] ++
      (issue.map fun i => [("issue", toJson i)]).getD [])
    match ← call ctx .post ["filestores", "hstore", "upload-url"] (some actor) body with
    | .ok j => pure ((j.getObjValAs? String "key").toOption.getD "")
    | .error _ => pure ""
  let attach (actor : Actor) (issue : IssueId) (key : String) :=
    call ctx .post ["issues", toString issue.val, "artifacts"] (some actor)
      (Json.mkObj [("kind", "file"), ("payload", Json.mkObj [("store", "hstore"), ("key", Json.str key)])])
  let refused (r : Except ApiError Json) := match r with | .error (.unprocessable _) => true | _ => false
  let linked (r : Except ApiError Json) := match r with
    | .ok j => match j.getObjVal? "display" with
      | .ok d => (d.getObjValAs? String "url").toOption.isSome
      | .error _ => false
    | .error _ => false
  let k1 ← mint a (some i1.id)
  let onOwn ← attach a i1.id k1
  let onOther ← attach a i2.id k1
  let k2 ← mint a none
  let byOther ← attach b i2.id k2
  let byMinter ← attach a i2.id k2
  let elsewhere ← attach a i1.id k2
  let handWritten ← attach a i1.id "uploads/not-issued.pdf"
  -- Editing a file artifact over to a key that belongs to another issue is refused too.
  let artId := match onOwn with | .ok j => (j.getObjValAs? Int "id").toOption.getD 0 | .error _ => 0
  let edit ← call ctx .patch ["artifacts", toString artId] (some a)
    (Json.mkObj [("payload", Json.mkObj [("store", "hstore"), ("key", Json.str k2)])])
  let detail ← call ctx .get ["issues", toString i1.id.val] none
  let detailLinks := match detail with
    | .ok j => match j.getObjValAs? (Array Json) "attachedArtifacts" with
      | .ok arts => arts.filterMap fun (art : Json) =>
          (art.getObjVal? "display" |>.toOption).bind (fun d => (d.getObjValAs? String "url").toOption)
      | .error _ => #[]
    | .error _ => #[]
  -- Files attached before keys were recorded keep their link: the migration records them.
  let legacyKey := "uploads/legacy.pdf"
  let _ ← ctx.withDb (createArtifact · i2.id
    { kind := "file", payload := Json.mkObj [("store", "hstore"), ("key", Json.str legacyKey)] })
  -- Only on the upgrade to the version that records keys, not on every start.
  ctx.withDb migrate
  let notOnRestart ← ctx.withRead (getFileUpload · "hstore" legacyKey)
  ctx.withDb fun db => do
    db exec!"UPDATE schema_version SET version = 16"
    migrate db
  let legacy ← ctx.withRead (getFileUpload · "hstore" legacyKey)
  pure [
    ("file artifacts: store configured", errs.isEmpty),
    ("file artifacts: minting records the key", !k1.isEmpty && (← ctx.withRead (getFileUpload · "hstore" k1)).isSome),
    ("file artifacts: a key minted for an issue attaches there, with a link", linked onOwn),
    ("file artifacts: and not on another issue", refused onOther),
    ("file artifacts: a key minted without an issue is not attachable by someone else", refused byOther),
    ("file artifacts: its minter attaches it, with a link", linked byMinter),
    ("file artifacts: which binds it to that issue", refused elsewhere),
    ("file artifacts: a key the server never issued is refused", refused handWritten),
    ("file artifacts: an edit to another issue's key is refused", refused edit),
    ("file artifacts: the issue detail signs the link", detailLinks.size == 1),
    ("file artifacts: files attached before the change are recorded on their issue",
      legacy.map (·.2) == some (some i2.id)),
    ("file artifacts: but only on the upgrade, not on a restart", notOnRestart.isNone),
    ("file artifacts: minting for an issue that does not exist is refused",
      match ← call ctx .post ["filestores", "hstore", "upload-url"] (some a)
          (Json.mkObj [("filename", "x"), ("issue", 4242)]) with
      | .error (.notFound _) => true | _ => false)]

/-! ## Email addresses from sign-ins are matched ignoring case -/

def emailCaseChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "email-case"
  let existing ← ctx.withDb (createActor · { email := "Robin@Example.org", displayName := "Robin" })
  let claims : SignInClaims := { provider := "op", issuer := "https://op.test", subject := "s-1",
                                 email := some "robin@EXAMPLE.org", emailVerified := true }
  let linked ← ctx.withDb (signInIdentity · claims true)
  let refused ← ctx.withDb (signInIdentity · { claims with subject := "s-2" } false)
  let config : Config := { adminEmails := ["Admin@Example.org"] }
  pure [
    ("email case: an OIDC sign-in links to the actor whose address differs only in case",
      match linked with | .ok (a, .linked) => a.id == existing.id | _ => false),
    ("email case: and is refused, not duplicated, when linking is off",
      refused matches .error _ && (← ctx.withRead listActors).size == 1),
    ("email case: admin emails match ignoring case",
      config.isAdminEmail "admin@example.ORG" && !config.isAdminEmail "other@example.org")]

/-! ## GitHub sign-in links by email only when configured to -/

def githubLinkChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "github-link"
  let existing ← ctx.withDb (createActor · { email := "Alice@Example.org", displayName := "Alice" })
  let before := (← ctx.withRead listActors).size
  let refused ← ctx.withDb (upsertGithubActor · "101" "alice@example.org" "alice" false)
  let after := (← ctx.withRead listActors).size
  let linked ← ctx.withDb (upsertGithubActor · "101" "alice@example.org" "alice" true)
  -- Once linked, the GitHub id finds the actor whatever the setting.
  let again ← ctx.withDb (upsertGithubActor · "101" "alice@example.org" "alice" false)
  let fresh ← ctx.withDb (upsertGithubActor · "202" "bob@example.org" "bob" false)
  let path : System.FilePath := "/tmp/taxis-hardening-github.toml"
  IO.FS.writeFile path "[auth.github]\nclientId = \"x\"\nclientSecret = \"y\"\nlinkVerifiedEmail = true\n"
  let loaded ← Config.load (some path) "/tmp/taxis-hardening-github.env.absent"
  pure [
    ("github sign-in: an existing email is not linked by default", refused matches .error _),
    ("github sign-in: nor is a second actor created for it",
      before == after),
    ("github sign-in: with linkVerifiedEmail it links, ignoring case",
      match linked with | .ok a => a.id == existing.id | .error _ => false),
    ("github sign-in: a linked account signs in as its actor",
      match again with | .ok a => a.id == existing.id | .error _ => false),
    ("github sign-in: a new address gets a new actor",
      match fresh with | .ok a => a.id != existing.id && a.email == "bob@example.org" | .error _ => false),
    ("github sign-in: linking is off unless configured", !({} : Config).githubLinkVerifiedEmail),
    ("github sign-in: auth.github.linkVerifiedEmail is read", loaded.config.githubLinkVerifiedEmail),
    ("github sign-in: a refusal goes back to the tracker with its message",
      let r := signInRefused "an account with the address a@b.c already exists" false
      r.status == .found && r.headers.any fun (k, v) => k == "Location" &&
        v == "/?signInError=an%20account%20with%20the%20address%20a%40b.c%20already%20exists")]

/-! ## Sessions -/

/-- The ids stored in the session table. -/
def storedSessionIds (ctx : AppContext) : IO (Array String) :=
  ctx.withRead fun db => do (← db query!"SELECT id FROM sessions ORDER BY id" as String).toArray

/-- A request carrying `cookie`, resolved the way the server resolves its own. -/
def resolveWithCookie (ctx : AppContext) (cookie : String) : IO (Option Actor) := do
  let req : Req := { method := .get, segments := ["me"], query := fun _ => none, body := "",
                     header := fun h => if h == "cookie" then some cookie else none }
  pure (← resolveActor ctx req).actor

def sessionChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "sessions" { publicBaseUrl := "https://taxis.test", devLogin := true }
  let a ← ctx.withDb (createActor · { email := "a@x.io", displayName := "A" })
  let token ← randomToken
  ctx.withDb (createSession · token a.id sessionTtl)
  let ids ← storedSessionIds ctx
  let found ← ctx.withRead (sessionActor · token)
  -- Expired sessions go when maintenance runs.
  ctx.withDb (createSession · "expired-token" a.id (-10))
  let withExpired := (← storedSessionIds ctx).size
  runMaintenance ctx
  let afterPrune := (← storedSessionIds ctx).size
  -- Signing in over https: the cookie carries `__Host-`, and the body no session.
  let loginReq : Req :=
    { method := .post, segments := ["auth", "dev-login"], query := fun _ => none,
      body := (Json.mkObj [("email", "b@x.io")]).compress }
  let login : Except ApiError ApiResponse ← (dispatch ctx loginReq).run
  let setCookie := match login with
    | .ok r => (r.headers.find? (fun (h : String × String) => h.1 == "Set-Cookie")).map Prod.snd
    | .error _ => none
  let cookieToken := setCookie.bind fun (c : String) => ((c.splitOn ";").head!.splitOn "=")[1]?
  let bodyHasToken := match login with
    | .ok r => (r.body.getObjVal? "token").toOption.isSome
    | .error _ => true
  let tok := cookieToken.getD ""
  let byHostCookie ← resolveWithCookie ctx s!"__Host-issues_session={tok}"
  let byPlainCookie ← resolveWithCookie ctx s!"issues_session={tok}"
  let logoutReq : Req :=
    { method := .post, segments := ["auth", "logout"], query := fun _ => none, body := "",
      header := fun h => if h == "cookie" then some s!"__Host-issues_session={tok}" else none }
  let logout : Except ApiError ApiResponse ← (dispatch ctx logoutReq).run
  let cleared := match logout with
    | .ok r => (r.headers.find? (fun (h : String × String) => h.1 == "Set-Cookie")).map Prod.snd
    | .error _ => none
  let afterLogout ← resolveWithCookie ctx s!"__Host-issues_session={tok}"
  -- Plain http keeps the unprefixed name, which is all a browser accepts without `Secure`.
  let plain ← freshContext "sessions-http"
  let p ← plain.withDb (createActor · { email := "p@x.io", displayName := "P" })
  let ptok ← randomToken
  plain.withDb (createSession · ptok p.id sessionTtl)
  let plainResolved ← resolveWithCookie plain s!"issues_session={ptok}"
  -- Sessions stored before they were hashed end on upgrade.
  plain.withDb fun db => do
    db exec!"INSERT INTO sessions (id, actor_id, expires_at) VALUES ('plaintext', {p.id}, unixepoch() + 100)"
    db exec!"UPDATE schema_version SET version = 16"
    migrate db
  let afterUpgrade ← storedSessionIds plain
  pure [
    ("sessions: only the token's digest is stored",
      ids == #[Crypto.sha256Hex token] && !ids.contains token),
    ("sessions: the token finds its actor", found.map (·.id) == some a.id),
    ("sessions: maintenance removes expired sessions", withExpired == 2 && afterPrune == 1),
    ("sessions: on https the cookie is __Host- prefixed and Secure",
      setCookie.any fun (c : String) => c.startsWith "__Host-issues_session=" && (c.splitOn "; ").contains "Secure"
        && (c.splitOn "; ").contains "Path=/" && (c.splitOn "; ").contains "HttpOnly"),
    ("sessions: the sign-in body carries no session token", login matches .ok _ && !bodyHasToken),
    ("sessions: the __Host- cookie signs the request in", byHostCookie.any (·.email == "b@x.io")),
    ("sessions: an unprefixed cookie does not, on https", byPlainCookie.isNone),
    ("sessions: logout clears the same cookie",
      cleared.any fun (c : String) => c.startsWith "__Host-issues_session=;" && (c.splitOn "; ").contains "Secure"
        && (c.splitOn "; ").contains "Max-Age=0"),
    ("sessions: logout ends the session", afterLogout.isNone),
    ("sessions: on http the cookie keeps its plain name", plainResolved.map (·.id) == some p.id),
    ("sessions: sessions stored in plain text end on upgrade", afterUpgrade.isEmpty)]

/-! ## Signing keys are read again on a schedule -/

def jwksRefreshChecks : IO (List (String × Bool)) := do
  let fetches ← IO.mkRef 0
  let http : HttpJson := fun _ url _ _ => do
    if url == "https://op.test/jwks" then
      fetches.modify (· + 1)
      return .ok (Json.mkObj [("keys", Json.arr #[])])
    return .error "not found"
  let base ← freshContext "jwks-refresh"
  let ctx := { base with http }
  let p : OidcProvider := { name := "op", label := "OP", issuer := "https://op.test", clientId := "c" }
  let d : Oidc.Discovery := { issuer := "https://op.test", authorizationEndpoint := "https://op.test/a",
                              tokenEndpoint := "https://op.test/t", jwksUri := "https://op.test/jwks" }
  let e : Oidc.Expect := { issuers := #["https://op.test"], clientId := "c", nonce := "n", now := 0 }
  let b64 (j : Json) := Crypto.base64UrlEncode j.compress.toUTF8
  -- A well-formed token naming a key the (empty) key set does not hold.
  let token := s!"{b64 (Json.mkObj [("alg", "RS256"), ("kid", "k1")])}.{b64 (Json.mkObj [])}.c2ln"
  let _ ← oidcVerifyIdToken ctx p d e token
  let first ← fetches.get
  -- Within the refetch gap, an unknown key does not prompt another fetch.
  let _ ← oidcVerifyIdToken ctx p d e token
  let second ← fetches.get
  -- Keys older than `jwksTtl` are read again before they are used.
  let age (seconds : Int) : IO Unit := ctx.oidcCache.modify fun m =>
    let entry : OidcCacheEntry := (m.get? "op").getD {}
    m.insert "op" { entry with keysAt := entry.keysAt - seconds }
  age jwksTtl
  let _ ← oidcVerifyIdToken ctx p d e token
  let third ← fetches.get
  -- And an unknown key prompts a fetch once the gap has passed.
  age jwksRefetchGap
  let _ ← oidcVerifyIdToken ctx p d e token
  let fourth ← fetches.get
  pure [
    ("jwks: keys are fetched on first use", first == 1),
    ("jwks: not again straight away", second == 1),
    ("jwks: again once they are older than jwksTtl", third == 2),
    ("jwks: again for an unknown key once the gap has passed", fourth == 3)]

/-- When reading the keys again fails, the keys read before are used. -/
def jwksStaleChecks : IO (List (String × Bool)) := do
  let failing ← IO.mkRef false
  let fetches ← IO.mkRef 0
  let http : HttpJson := fun _ url _ _ => do
    if url == "https://op.test/jwks" then
      fetches.modify (· + 1)
      if ← failing.get then return .error "unreachable"
      return .ok (Json.mkObj [("keys", Json.arr #[])])
    return .error "not found"
  let base ← freshContext "jwks-stale"
  let ctx := { base with http }
  let p : OidcProvider := { name := "op", label := "OP", issuer := "https://op.test", clientId := "c" }
  let d : Oidc.Discovery := { issuer := "https://op.test", authorizationEndpoint := "https://op.test/a",
                              tokenEndpoint := "https://op.test/t", jwksUri := "https://op.test/jwks" }
  let e : Oidc.Expect := { issuers := #["https://op.test"], clientId := "c", nonce := "n", now := 0 }
  let b64 (j : Json) := Crypto.base64UrlEncode j.compress.toUTF8
  let token := s!"{b64 (Json.mkObj [("alg", "RS256"), ("kid", "k1")])}.{b64 (Json.mkObj [])}.c2ln"
  -- Never read: a failed fetch is the answer.
  failing.set true
  let neverRead ← oidcVerifyIdToken ctx p d e token
  failing.set false
  let _ ← oidcVerifyIdToken ctx p d e token
  -- Read once, then stale and unreachable: the old keys are used, and fetched for only once.
  ctx.oidcCache.modify fun m =>
    let entry : OidcCacheEntry := (m.get? "op").getD {}
    m.insert "op" { entry with keysAt := entry.keysAt - jwksTtl }
  failing.set true
  let before ← fetches.get
  let stale ← oidcVerifyIdToken ctx p d e token
  let after ← fetches.get
  let unreadable (r : Except String Oidc.Claims) :=
    match r with | .error m => mentions m "could not read" | .ok _ => false
  pure [
    ("jwks: without keys read before, a failed fetch refuses", unreadable neverRead),
    ("jwks: once stale and unreachable, the keys read before are used",
      stale matches .error _ && !unreadable stale),
    ("jwks: and the failed fetch is not repeated for an unknown key", after == before + 1)]

/-! ## Size limits -/

/-- Call `dispatch` with a query string, answering the whole response. -/
def callQ (ctx : AppContext) (segments : List String) (query : List (String × String))
    (actor : Option Actor := none) (method : Std.Http.Method := .get) :
    IO (Except ApiError ApiResponse) := do
  let req : Req := { method, segments, query := (query.lookup ·), body := "{}", actor }
  (dispatch ctx req).run

def sizeLimitChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "size-limits"
  let a ← ctx.withDb (createActor · { email := "a@x.io", displayName := "A" })
  let admin ← ctx.withDb (createActor · { email := "root@x.io", displayName := "Root" })
  ctx.withDb (setActorAdmin · admin.id true)
  let admin := { admin with admin := true }
  let n := issueListMaxLimit + 5
  ctx.withDb fun db => do
    for i in [0:n] do let _ ← createIssue db { title := s!"issue {i}" }
  let size (r : Except ApiError ApiResponse) := match r with
    | .ok resp => (resp.body.getArr?.toOption.map (·.size)).getD 0
    | .error _ => 0
  let next (r : Except ApiError ApiResponse) := match r with
    | .ok resp => (resp.headers.find? (fun (h : String × String) => h.1 == "X-Next-Offset")).map Prod.snd
    | .error _ => none
  let all ← callQ ctx ["issues"] []
  let asked ← callQ ctx ["issues"] [("limit", "100000")]
  let rest ← callQ ctx ["issues"] [("offset", toString issueListMaxLimit)]
  let index ← callQ ctx ["issues", "index"] [("limit", "100000")]
  let tooManyIds ← callQ ctx ["issues", "index"]
    [("ids", ",".intercalate ((List.range 1001).map toString))]
  let mcp ← call ctx .post ["mcp"] none (Json.mkObj [("jsonrpc", "2.0"), ("id", 1),
    ("method", "tools/call"), ("params", Json.mkObj [("name", "taxis_list_issues"),
      ("arguments", Json.mkObj [])])])
  let mcpCount := match mcp with
    | .ok j => ((j.getObjVal? "result" >>= (·.getObjValAs? (Array Json) "content")).toOption.bind
        (·[0]?) |>.bind (fun (c : Json) => (c.getObjValAs? String "text").toOption)
        |>.bind (fun t => (Json.parse t).toOption) |>.bind (fun (x : Json) => x.getArr?.toOption)
        |>.map (·.size)).getD 0
    | .error _ => 0
  let graph ← callQ ctx ["graph"] []
  let graphTruncated := match graph with
    | .ok r => (r.body.getObjValAs? Bool "truncated").toOption == some false
    | .error _ => false
  let refreshByMember ← callQ ctx ["repo-graph", "refresh"] [] (some a) .post
  let refreshByAdmin ← callQ ctx ["repo-graph", "refresh"] [] (some admin) .post
  let notifications ← callQ ctx ["me", "notifications"] [("limit", "100000")] (some a)
  pure [
    ("limits: /issues answers at most one page", size all == issueListMaxLimit),
    ("limits: and says where the next starts", next all == some (toString issueListMaxLimit)),
    ("limits: a larger limit is capped", size asked == issueListMaxLimit),
    ("limits: the rest is a page further", size rest == 5 && next rest == none),
    ("limits: the index pages too", size index == n && next index == none),
    ("limits: the index refuses too many ids", tooManyIds matches .error (.badRequest _)),
    ("limits: the MCP issue list answers its default page", mcpCount == mcpListIssuesLimit),
    ("limits: the graph says whether it is complete", graphTruncated),
    ("limits: notifications are capped", notifications matches .ok _),
    ("limits: refreshing the repository graph needs an admin",
      refreshByMember matches .error (.forbidden _)),
    ("limits: an admin may refresh it", refreshByAdmin matches .ok _)]

/-! ## Outgoing URL segments -/

def urlSegmentChecks : IO (List (String × Bool)) := do
  let ok (e : Except String String) (v : String) := match e with | .ok x => x == v | .error _ => false
  let refused (e : Except String String) := e matches .error _
  -- None of these reach the network: each is refused before a request is built.
  let db ← Db.connect "/tmp/issues-url-segments-test.sqlite"
  let ci ← Plugins.githubCiEvaluate db .null default
    #[{ id := ⟨1⟩, kind := "github-branch",
        payload := Json.mkObj [("owner", ".."), ("repo", "x"), ("branch", "main")] }]
  let pr ← Plugins.githubPrStatusEvaluate db .null default
    #[{ id := ⟨1⟩, kind := "github-pr",
        payload := Json.mkObj [("url", "https://github.com/o/r/pull/1%2F..%2F..%2Fuser")] }]
  let prEmpty ← Plugins.githubPrStatusEvaluate db .null default
    #[{ id := ⟨1⟩, kind := "github-pr", payload := Json.mkObj [("url", "https://github.com/o/r/pull/")] }]
  let prQuery ← Plugins.githubPrStatusEvaluate db .null default
    #[{ id := ⟨1⟩, kind := "github-pr", payload := Json.mkObj [("url", "https://github.com/o/r/pull/?x=1")] }]
  let imp ← Import.fetchGithubIssues "o" "../../user" "open"
  let impState ← Import.fetchGithubIssues "o" "r" "open&x=1"
  let gdoc ← Import.fetchGoogleDocText "../../about" "token"
  let file ← Plugins.githubFetchFile { canonical := "github.com/o/r", host := "github.com", owner := "o", name := "r", url := "https://github.com/o/r" } "../secret"
  pure [
    ("url segments: an empty pull request number is refused",
      prEmpty.1 == .error && prQuery.1 == .error),
    ("url segments: a plain name is kept", ok (Http.urlSegment "owner" "leanprover") "leanprover"),
    ("url segments: other characters are escaped", ok (Http.urlSegment "owner" "a b?#") "a%20b%3F%23"),
    ("url segments: '..' is refused", refused (Http.urlSegment "owner" "..")),
    ("url segments: '/' is refused in a segment", refused (Http.urlSegment "repository" "a/b")),
    ("url segments: an empty segment is refused", refused (Http.urlSegment "owner" "")),
    ("url segments: a branch with slashes is one escaped segment",
      ok (Http.urlRef "branch" "feature/x") "feature%2Fx"),
    ("url segments: a branch with '..' is refused", refused (Http.urlRef "branch" "a/../b")),
    ("url segments: a file path keeps its slashes", ok (Http.urlPath "path" "src/a b.lean") "src/a%20b.lean"),
    ("url segments: a file path with '..' is refused", refused (Http.urlPath "path" "../x")),
    ("url segments: github-ci refuses a bad owner", ci.1 == .error),
    ("url segments: github-pr-status refuses a bad number", pr.1 == .error),
    ("url segments: the GitHub import refuses a bad repository", imp matches .error _),
    ("url segments: the GitHub import refuses an unknown state", impState matches .error _),
    ("url segments: the Google Docs import refuses a bad id", gdoc matches .error _),
    ("url segments: the forge refuses a path with '..'", file matches .error _)]

/-! ## Response headers -/

/-- The response headers `curl` reports for a `GET` of `url`, lowercased. -/
def headersOf (url : String) : IO String := do
  let out ← IO.Process.output { cmd := "curl", args := #["-s", "-D", "-", "-o", "/dev/null", url] }
  pure out.stdout.toLower

def headerChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "headers" { frontendDir := "/tmp/issues-headers-test-frontend" }
  let (http, base) ← serveLocal (AppHandler.mk ctx)
  let api ← headersOf s!"{base}/api/health"
  let missing ← headersOf s!"{base}/api/nothing-here"
  let static ← headersOf s!"{base}/index.html"
  let docs ← headersOf s!"{base}/docs"
  http.shutdown.block
  let secured (h : String) :=
    mentions h "x-content-type-options: nosniff" && mentions h "referrer-policy: same-origin"
  pure [
    ("headers: an API response carries them", secured api),
    ("headers: an API error carries them", secured missing),
    ("headers: a static response carries them", secured static),
    ("headers: the API reference carries them", secured docs),
    ("headers: swagger-ui is pinned to one release",
      mentions OpenApi.docsHtml "swagger-ui-dist@5.36.0/" && !mentions OpenApi.docsHtml "swagger-ui-dist@5/"),
    ("headers: both swagger-ui files carry an integrity hash",
      (OpenApi.docsHtml.splitOn "integrity='sha384-").length == 3)]

/-! ## The command-line client pages through the issue list -/

def clientPagingChecks : IO (List (String × Bool)) := do
  let ctx ← freshContext "client-paging"
  let total := Client.issuePageSize + 205
  ctx.withDb fun db => withTransaction db do
    for i in [0:total] do
      db exec!"INSERT INTO issues (title) VALUES ({s!"issue {i}"})"
  let (http, base) ← serveLocal (AppHandler.mk ctx)
  let cfg : Client.Config := { url := base }
  let all ← Client.listIssues cfg
  let capped ← Client.listIssues cfg (limit := some (Client.issuePageSize + 100))
  let tail ← Client.listIssues cfg (limit := some 10) (offset := some (total - 3))
  let page ← Http.request "GET" s!"{base}/api/issues?limit=5" (readHeaders := #["X-Next-Offset"])
  http.shutdown.block
  let ids (r : Except String (Array Issue)) := (r.toOption.getD #[]).map (·.id)
  pure [
    ("client paging: a full page names the next offset",
      match page with | .ok r => r.header? "x-next-offset" == some "5" | .error _ => false),
    ("client paging: every issue is read, past one page", (ids all).size == total
      && ((ids all).toList.eraseDups).length == total),
    ("client paging: a limit above the page size is met in full",
      (ids capped).size == Client.issuePageSize + 100),
    ("client paging: offset and limit near the end", (ids tail).size == 3)]

/-! ## The OpenAPI document describes the bounds -/

def openApiChecks : List (String × Bool) :=
  let path (p : String) : Json :=
    (OpenApi.spec.getObjValD "paths").getObjValD p
  let params (p m : String) : String := (((path p).getObjValD m).getObjValD "parameters").compress
  let ok200 (p m : String) : Json := ((((path p).getObjValD m).getObjValD "responses").getObjValD "200")
  [("openapi: upload-url takes an issue",
      mentions ((path "/filestores/{name}/upload-url").compress) "\"issue\""),
   ("openapi: the index takes offset and names its 5000 cap",
      mentions (params "/issues/index" "get") "\"offset\"" && mentions (path "/issues/index").compress "5000"),
   ("openapi: list pages carry X-Next-Offset",
      mentions (ok200 "/issues" "get").compress "X-Next-Offset"
        && mentions (ok200 "/issues/index" "get").compress "X-Next-Offset"),
   ("openapi: /issues names its default limit", mentions (params "/issues" "get") "1000 when not given"),
   ("openapi: the graph schema has truncated",
      mentions (((OpenApi.spec.getObjValD "components").getObjValD "schemas").getObjValD "Graph").compress "truncated"),
   ("openapi: repo-graph refresh documents 403",
      ((((path "/repo-graph/refresh").getObjValD "post").getObjValD "responses").getObjVal? "403").isOk)]

def hardeningChecks : IO (List (String × Bool)) := do
  -- The checks here fetch from servers on this machine, which checks only reach when it is listed.
  let before ← currentConfig
  setCurrentConfig { before with
    checksAllowInternal := #[.range (Http.IpRange.parse? "127.0.0.1").get!] }
  let checkRuns := (← checkRunChecks) ++ (← checkOrderingChecks) ++ (← checkCredentialChecks)
  setCurrentConfig before
  pure (checkRuns ++ (← fileArtifactChecks) ++ (← emailCaseChecks) ++
    (← githubLinkChecks) ++ (← sessionChecks) ++ (← jwksRefreshChecks) ++ (← jwksStaleChecks) ++
    (← sizeLimitChecks) ++ (← urlSegmentChecks) ++ (← headerChecks) ++ (← clientPagingChecks) ++ openApiChecks)

end Taxis.Tests
