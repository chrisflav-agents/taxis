import Taxis.Db.Connection
import Taxis.Db.Visibility

/-!
# Participants and notifications

Participants opt in to an issue's activity (automatically as creator/assignee, or explicitly via
`addParticipant`); `fanOutNotification` is the single place that turns one piece of activity into
one notification row per participant, excluding whoever triggered it.

A notification has two independent flags: `read` (seen — set when the recipient clicks through to
the issue) and `done` (resolved — set only by an explicit "mark as done" action). Viewing a
notification never implies it's done.
-/

open Lean

namespace Taxis.Db

/-- Add `actorId` as a participant of `issueId`, if not already one. -/
def addParticipant (db : Conn) (issueId : IssueId) (actorId : ActorId) : IO Unit := do
  db exec!"INSERT OR IGNORE INTO issue_participants (issue_id, actor_id) VALUES ({issueId}, {actorId})"

/-- Remove `actorId` as a participant of `issueId`. -/
def removeParticipant (db : Conn) (issueId : IssueId) (actorId : ActorId) : IO Unit := do
  db exec!"DELETE FROM issue_participants WHERE issue_id = {issueId} AND actor_id = {actorId}"

/-- All participants of an issue. -/
def listParticipants (db : Conn) (issueId : IssueId) : IO (Array ActorId) := do
  (← db query!"SELECT actor_id FROM issue_participants WHERE issue_id = {issueId} ORDER BY actor_id" as ActorId).toArray

/-- Whether `actorId` participates in `issueId`. -/
def isParticipant (db : Conn) (issueId : IssueId) (actorId : ActorId) : IO Bool := do
  let rows ← (← db query!"SELECT actor_id FROM issue_participants WHERE issue_id = {issueId} AND actor_id = {actorId}" as ActorId).toArray
  pure !rows.isEmpty

/-- Notify every participant of `issueId` about one piece of activity, except `exclude` (the actor
    who triggered it, if any) — so nobody gets notified about their own action. -/
def fanOutNotification (db : Conn) (issueId : IssueId) (exclude : Option ActorId)
    (kind : String) (data : Json := Json.mkObj []) : IO Unit := do
  let participants ← listParticipants db issueId
  let dataStr := data.compress
  for actorId in participants do
    if (exclude.map (·.val)) != some actorId.val then
      db exec!"INSERT INTO notifications (actor_id, issue_id, kind, data) VALUES ({actorId}, {issueId}, {kind}, {dataStr})"

/-- Notify exactly one actor about one piece of activity (unlike `fanOutNotification`, which fans
    out to every participant) — used for a targeted review request. -/
def notifyActor (db : Conn) (actorId : ActorId) (issueId : IssueId) (kind : String)
    (data : Json := Json.mkObj []) : IO Unit := do
  let dataStr := data.compress
  db exec!"INSERT INTO notifications (actor_id, issue_id, kind, data) VALUES ({actorId}, {issueId}, {kind}, {dataStr})"

private structure NotificationRow where
  id : NotificationId
  actorId : ActorId
  issueId : IssueId
  issueTitle : String
  kind : String
  data : String
  read : Bool
  done : Bool
  createdAt : Timestamp
deriving SQLite.Row, Inhabited

private def NotificationRow.toNotification (r : NotificationRow) : Notification :=
  { id := r.id, actorId := r.actorId, issueId := r.issueId, issueTitle := r.issueTitle, kind := r.kind,
    data := (Json.parse r.data).toOption.getD (Json.mkObj []), read := r.read, done := r.done, createdAt := r.createdAt }

/-- List `actorId`'s notifications, filtered and sorted. `readFilter`/`kind`/`doneFilter`/
    `parentId`/`labelId`/`q` narrow the result (each `none` disables that filter); `q` matches the
    notification's issue title. `limit`/`offset` page it (a `none` limit returns everything).

    Only notifications about issues the recipient may currently see (`actorGroups` are theirs; see
    `Db.Visibility`): a participant who has since lost sight of an issue — restricted, or filed
    under something restricted — must not keep reading its title here. -/
def listNotifications (db : Conn) (actorId : ActorId) (actorGroups : Option (Array GroupId))
    (readFilter : Option Bool := none)
    (kind : Option String := none) (doneFilter : Option Bool := none)
    (parentId : Option IssueId := none) (labelId : Option LabelId := none) (q : Option String := none)
    (sortAsc : Bool := false) (limit : Option Nat := none) (offset : Nat := 0) :
    IO (Array Notification) := do
  let lim : Int64 := match limit with | some n => Int64.ofNat n | none => -1
  let off : Int64 := Int64.ofNat offset
  let qlike := q.map (fun s => "%" ++ s ++ "%")
  let order := if sortAsc then "ASC" else "DESC"
  let stmt ← SQLite.prepare db (
    "SELECT n.id, n.actor_id, n.issue_id, i.title, n.kind, n.data, n.read, n.done, n.created_at
     FROM notifications n JOIN issues i ON i.id = n.issue_id
     WHERE n.actor_id = ?1
       AND (?2 IS NULL OR n.read = ?2)
       AND (?3 IS NULL OR n.kind = ?3)
       AND (?4 IS NULL OR n.done = ?4)
       AND (?5 IS NULL OR i.parent_id = ?5)
       AND (?6 IS NULL OR i.id IN (SELECT issue_id FROM issue_labels WHERE label_id = ?6))
       AND (?7 IS NULL OR i.title LIKE ?7)
       AND (" ++ visibilitySql actorGroups "n.issue_id" ++ ")
     ORDER BY n.id " ++ order ++ "
     LIMIT ?8 OFFSET ?9")
  SQLite.NullableQueryParam.bind stmt 1 (some actorId.val)
  SQLite.NullableQueryParam.bind stmt 2 (readFilter.map (if · then (1 : Int64) else 0))
  SQLite.NullableQueryParam.bind stmt 3 kind
  SQLite.NullableQueryParam.bind stmt 4 (doneFilter.map (if · then (1 : Int64) else 0))
  SQLite.NullableQueryParam.bind stmt 5 (parentId.map (·.val))
  SQLite.NullableQueryParam.bind stmt 6 (labelId.map (·.val))
  SQLite.NullableQueryParam.bind stmt 7 qlike
  SQLite.NullableQueryParam.bind stmt 8 (some lim)
  SQLite.NullableQueryParam.bind stmt 9 (some off)
  let rows ← (stmt.resultsAs NotificationRow).toArray
  pure (rows.map NotificationRow.toNotification)

private structure CountRow where
  n : Int64
deriving SQLite.Row, Inhabited

/-- Number of unread notifications for `actorId`, over the same issues `listNotifications` would
    show them. -/
def unreadNotificationCount (db : Conn) (actorId : ActorId) (actorGroups : Option (Array GroupId)) :
    IO Nat := do
  let stmt ← SQLite.prepare db (
    "SELECT COUNT(*) FROM notifications n
     WHERE n.actor_id = ?1 AND n.read = 0
       AND (" ++ visibilitySql actorGroups "n.issue_id" ++ ")")
  SQLite.NullableQueryParam.bind stmt 1 (some actorId.val)
  let rows ← (stmt.resultsAs CountRow).toArray
  pure ((rows[0]?.map (·.n.toNatClampNeg)).getD 0)

/-- Mark one notification read, only if it belongs to `actorId`. Returns whether it existed.
    Does *not* mark it done — reading and resolving are independent. -/
def markNotificationRead (db : Conn) (id : NotificationId) (actorId : ActorId) : IO Bool := do
  let rows ← (← db query!"UPDATE notifications SET read = 1 WHERE id = {id} AND actor_id = {actorId} RETURNING id" as NotificationId).toArray
  pure !rows.isEmpty

/-- Mark every one of `actorId`'s notifications read. -/
def markAllNotificationsRead (db : Conn) (actorId : ActorId) : IO Unit := do
  db exec!"UPDATE notifications SET read = 1 WHERE actor_id = {actorId} AND read = 0"

/-- Mark one notification done (and, implicitly, read), only if it belongs to `actorId`. Returns
    whether it existed. -/
def markNotificationDone (db : Conn) (id : NotificationId) (actorId : ActorId) : IO Bool := do
  let rows ← (← db query!"UPDATE notifications SET read = 1, done = 1 WHERE id = {id} AND actor_id = {actorId} RETURNING id" as NotificationId).toArray
  pure !rows.isEmpty

end Taxis.Db
