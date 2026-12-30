import Taxis.Server.Context
import Taxis.Checks.Engine

/-!
# Running checks in the server

`Checks.runCheck` does a whole run on one connection. In the server that connection would be the
write connection, and a check's evaluation can be an outgoing request that takes seconds — holding
the write mutex for all of it, so that every other change anyone makes waits on that one endpoint.
Here the run is split into its three steps instead: the inputs are read on a read connection, the
handler runs on a read-only connection opened for the purpose (so it waits on no other request and
no other request waits on it), and only writing the outcome takes the write connection.

At most `maxConcurrentCheckRuns` evaluations run at once; a run beyond that waits for a slot, so a
burst of run requests cannot open an unbounded number of outgoing requests.
-/

namespace Taxis.Server

/-- Run `act` once one of the `maxConcurrentCheckRuns` evaluation slots is free. -/
def withCheckRunSlot (ctx : AppContext) (act : IO α) : IO α := do
  let slot ← ctx.checkRunSlots.acquire
  let _ ← IO.wait slot.result?
  try act finally ctx.checkRunSlots.release

/-- Run `act` on a read-only connection of its own, outside every mutex the context holds. For
    evaluating checks, whose handlers may block on the network: nothing else is queued behind it. -/
def withEvaluationConn (ctx : AppContext) (act : Db.Conn → IO α) : IO α := do
  let conn ← Db.connectReadOnly ctx.config.dbPath
  act conn

/-- Evaluate one prepared check on `evalDb` and write its outcome under the write mutex. -/
private def evaluateAndRecord (ctx : AppContext) (evalDb : Db.Conn) (p : Checks.Pending) :
    IO (Option Check) := do
  let outcome ← withCheckRunSlot ctx (Checks.evaluate evalDb p)
  ctx.withDb (Checks.record · p outcome)

/-- Run check `id` now, holding the write mutex only to write its outcome. `none` if the check does
    not exist. -/
def runCheck (ctx : AppContext) (id : CheckId) : IO (Option Check) := do
  match ← ctx.withRead (Checks.prepare · id) with
  | .error c => pure c
  | .ok p => withEvaluationConn ctx (evaluateAndRecord ctx · p)

/-- Evaluate every check in the tracker, one at a time, each written as soon as it is evaluated.
    A check that cannot be evaluated is logged and skipped rather than ending the sweep. Returns the
    number of checks the sweep looked at. -/
def sweepChecks (ctx : AppContext) : IO Nat := do
  let checks ← ctx.withRead Db.allChecks
  withEvaluationConn ctx fun evalDb => do
    for (checkId, _) in checks do
      try
        match ← ctx.withRead (Checks.prepare · checkId) with
        | .error _ => pure ()
        | .ok p => let _ ← evaluateAndRecord ctx evalDb p
      catch e => IO.eprintln s!"[issues] check {checkId.val} could not be evaluated: {e}"
    pure checks.size

end Taxis.Server
