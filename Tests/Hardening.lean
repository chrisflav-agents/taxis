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

def hardeningChecks : IO (List (String × Bool)) := do
  pure ((← checkRunChecks))

end Taxis.Tests
