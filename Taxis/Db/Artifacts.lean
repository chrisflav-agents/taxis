import Taxis.Db.Connection
import Taxis.Domain.Input

/-!
# Artifact repository

Artifacts belong to a single issue. The opaque `payload` is stored as a JSON string.
-/

open Lean

namespace Taxis.Db

private structure ArtifactRow where
  id : ArtifactId
  kind : String
  payload : String
deriving SQLite.Row, Inhabited

private def ArtifactRow.toArtifact (r : ArtifactRow) : Artifact :=
  { id := r.id, kind := r.kind, payload := (Json.parse r.payload).toOption.getD .null }

/-- All artifacts attached to an issue. -/
def issueArtifacts (db : Conn) (issueId : IssueId) : IO (Array Artifact) := do
  let rows ← (← db query!"SELECT id, kind, payload FROM artifacts WHERE issue_id = {issueId} ORDER BY id" as ArtifactRow).toArray
  pure (rows.map ArtifactRow.toArtifact)

/-- Fetch a single artifact by id. -/
def getArtifact (db : Conn) (id : ArtifactId) : IO (Option Artifact) := do
  let rows ← (← db query!"SELECT id, kind, payload FROM artifacts WHERE id = {id}" as ArtifactRow).toArray
  pure (rows[0]?.map ArtifactRow.toArtifact)

/-- The issue an artifact is attached to, if any. -/
def artifactIssue (db : Conn) (id : ArtifactId) : IO (Option IssueId) := do
  let rows ← (← db query!"SELECT issue_id FROM artifacts WHERE id = {id}" as IssueId).toArray
  pure rows[0]?

/-- Attach a new artifact to an issue. -/
def createArtifact (db : Conn) (issueId : IssueId) (input : ArtifactInput) : IO Artifact := do
  let payloadStr := input.payload.compress
  let rows ← (← db query!"INSERT INTO artifacts (issue_id, kind, payload) VALUES ({issueId}, {input.kind}, {payloadStr})
    RETURNING id, kind, payload" as ArtifactRow).toArray
  pure (rows[0]!.toArtifact)

private structure IssueArtifactRow where
  issueId : IssueId
  id : ArtifactId
  kind : String
  payload : String
deriving SQLite.Row, Inhabited

/-- Every artifact of a kind across the whole tracker, each with the issue it hangs off. Used by
    views that are organised by artifact rather than by issue, such as the repository graph. -/
def artifactsOfKind (db : Conn) (kind : String) : IO (Array (IssueId × Artifact)) := do
  let rows ← (← db query!"SELECT issue_id, id, kind, payload FROM artifacts WHERE kind = {kind}
    ORDER BY id" as IssueArtifactRow).toArray
  pure (rows.map fun r =>
    (r.issueId, { id := r.id, kind := r.kind, payload := (Json.parse r.payload).toOption.getD .null }))

/-- The issue owning a `kind` artifact whose JSON payload contains `needle` as a substring. Used
    by imports/syncs to recognise an item that was already brought in before. -/
def findArtifactIssueByPayload (db : Conn) (kind needle : String) : IO (Option IssueId) := do
  let like := "%" ++ needle ++ "%"
  let rows ← (← db query!"SELECT issue_id FROM artifacts WHERE kind = {kind} AND payload LIKE {like} LIMIT 1" as IssueId).toArray
  pure rows[0]?

/-- Replace an artifact's payload, keeping its kind. Returns whether a row was updated.

    The kind is deliberately fixed: it selects the plugin that gives the payload its shape, so
    changing it would leave the stored payload describing nothing. Attaching a different kind is a
    delete and a create. -/
def updateArtifactPayload (db : Conn) (id : ArtifactId) (payload : Json) : IO Bool := do
  let payloadStr := payload.compress
  let updated ← (← db query!"UPDATE artifacts SET payload = {payloadStr} WHERE id = {id}
    RETURNING id" as ArtifactId).toArray
  pure !updated.isEmpty

/-- Delete an artifact. Returns whether a row was removed. -/
def deleteArtifact (db : Conn) (id : ArtifactId) : IO Bool := do
  let removed ← (← db query!"DELETE FROM artifacts WHERE id = {id} RETURNING id" as ArtifactId).toArray
  pure !removed.isEmpty

/-! ## File uploads -/

/-- Record that this server issued `key` in file store `store`, for `actorId`, and — when the
    upload named one — for `issueId`. -/
def recordFileUpload (db : Conn) (store key : String) (actorId : Option ActorId)
    (issueId : Option IssueId) : IO Unit := do
  db exec!"INSERT INTO file_uploads (store, object_key, actor_id, issue_id)
    VALUES ({store}, {key}, {actorId}, {issueId})"

private structure FileUploadRow where
  actorId : Option ActorId
  issueId : Option IssueId
deriving SQLite.Row, Inhabited

/-- Who a key was issued to and which issue it belongs to; `none` if this server never issued it. -/
def getFileUpload (db : Conn) (store key : String) : IO (Option (Option ActorId × Option IssueId)) := do
  let rows ← (← db query!"SELECT actor_id, issue_id FROM file_uploads
    WHERE store = {store} AND object_key = {key}" as FileUploadRow).toArray
  pure (rows[0]?.map fun r => (r.actorId, r.issueId))

/-- Let a `file` artifact on `issueId`, written by `actor`, name `key` in `store`: it must be a key
    this server issued, and belong to that issue — or to no issue yet, in which case it is bound to
    this one, provided it was issued to `actor` (or `actor` is an administrator). -/
def claimFileUpload (db : Conn) (store key : String) (issueId : IssueId) (actor : Option Actor) :
    IO (Except String Unit) := do
  let refused := .error s!"'{key}' is not a file uploaded to this issue through store '{store}'"
  match ← getFileUpload db store key with
  | none => pure refused
  | some (_, some owner) => pure (if owner == issueId then .ok () else refused)
  | some (minter, none) =>
    let mayClaim := match actor with
      | some a => a.admin || minter == some a.id
      | none => false
    if !mayClaim then return refused
    db exec!"UPDATE file_uploads SET issue_id = {issueId}
      WHERE store = {store} AND object_key = {key} AND issue_id IS NULL"
    pure (.ok ())

end Taxis.Db
