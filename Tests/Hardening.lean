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
  let kept ← stored ()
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
      editR matches .ok _ && !leaks editR && (kept.getObjValAs? String "authValue").toOption == some secret),
    ("check credentials: an edit sending it empty removes it",
      clearR matches .ok _ && (afterClear.getObjVal? "authValue").toOption.isNone
        && names clearR == some #[])]

def hardeningChecks : IO (List (String × Bool)) := do
  pure ((← checkRunChecks) ++ (← checkCredentialChecks))

end Taxis.Tests
