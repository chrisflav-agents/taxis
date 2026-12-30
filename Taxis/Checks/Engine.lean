import Taxis.Db
import Taxis.Plugins

/-!
# Check execution engine

Runs a check by looking up its handler by `kind`, evaluating it against the issue and the issue's
artifacts, and persisting the outcome. Also provides a whole-tracker sweep used by the background
scheduler.

A run is three steps, so that the slow one holds no lock: `prepare` reads what the evaluation
needs, `evaluate` runs the handler — which may make an outgoing request that takes seconds — and
`record` writes the outcome. The server runs the first on a read connection, the second on a
connection of its own, and only the last on the write connection (see `Server.runCheck`), so a
check waiting on a slow endpoint does not hold up every other write in the tracker.
-/

open Lean

namespace Taxis.Checks

/-- The number the next `prepare` gives its run. Runs are numbered in the order they start. -/
initialize runCounterRef : IO.Ref Nat ← IO.mkRef 0

/-- For each check, the number of the run whose outcome it last recorded: an outcome from a run
    that started before it is older and is not written over it. -/
initialize recordedRunRef : IO.Ref (Std.HashMap Int64 Nat) ← IO.mkRef {}

/-- Everything evaluating one check needs, read out of the database by `prepare`. -/
structure Pending where
  check : Check
  issue : Issue
  artifacts : Array Artifact
  /-- `none` if no handler is registered for the check's kind, which evaluates to an error. -/
  handler : Option Plugins.CheckHandler
  /-- When the run started, relative to the other runs in this process (see `record`). -/
  run : Nat := 0

/-- Read what evaluating check `id` needs. `.error c` when there is nothing to evaluate: `none` if
    the check does not exist, `some check` (unchanged) if its issue does not. -/
def prepare (db : Db.Conn) (id : CheckId) : IO (Except (Option Check) Pending) := do
  match ← Db.getCheck db id with
  | none => pure (.error none)
  | some check =>
    match ← Db.checkIssue db id with
    | none => pure (.error (some check))
    | some issueId =>
      match ← Db.getIssue db issueId with
      | none => pure (.error (some check))
      | some issue =>
        let artifacts ← Db.issueArtifacts db issueId
        let handler ← Plugins.checkHandler? check.kind
        let run ← runCounterRef.modifyGet fun n => (n + 1, n + 1)
        pure (.ok { check, issue, artifacts, handler, run })

/-- Run the handler. `db` is only read from, by the handlers that look up other issues or
    comments; the outcome is not written here. -/
def evaluate (db : Db.Conn) (p : Pending) : IO (CheckStatus × Option String) := do
  match p.handler with
  | none => pure (.error, some s!"no registered handler for check kind '{p.check.kind}'")
  | some handler =>
    try handler.evaluate db p.check.config p.issue p.artifacts
    catch e => pure (CheckStatus.error, some s!"evaluation raised: {e}")

/-- Write the outcome of evaluating `p` and return the check as it now stands (`none` if it was
    deleted meanwhile). The outcome is dropped if the check's config changed since `prepare` read
    it: it describes the old config, and the edit has already put the check back to `pending`. It
    is dropped too if a run that started later has already recorded its outcome, so two runs of
    one check that overlap leave the newer result, whichever finishes first. Callers serialise
    `record` (the server runs it under the write mutex). -/
def record (db : Db.Conn) (p : Pending) (outcome : CheckStatus × Option String) :
    IO (Option Check) := do
  match ← Db.getCheck db p.check.id with
  | none => pure none
  | some current =>
    if current.config != p.check.config then return some current
    if ((← recordedRunRef.get).get? p.check.id.val).any (· > p.run) then return some current
    Db.recordCheckResult db p.check.id outcome.1 outcome.2
    recordedRunRef.modify (·.insert p.check.id.val p.run)
    Db.getCheck db p.check.id

/-- Run a single check by id on one connection, persist and return the updated check. `none` if it
    doesn't exist. The server does not use this — it splits the steps across connections — but it
    is the whole run in one place, for callers that hold a connection of their own. -/
def runCheck (db : Db.Conn) (id : CheckId) : IO (Option Check) := do
  match ← prepare db id with
  | .error c => pure c
  | .ok p => record db p (← evaluate db p)

/-- Evaluate every check in the tracker on one connection. Returns the number of checks run. -/
def sweep (db : Db.Conn) : IO Nat := do
  let checks ← Db.allChecks db
  for (checkId, _) in checks do
    let _ ← runCheck db checkId
  pure checks.size

end Taxis.Checks
