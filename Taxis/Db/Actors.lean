import Taxis.Db.Connection
import Taxis.Domain.Input

/-!
# Actor repository

Actors have a many-to-many relationship with groups via `actor_groups`.
-/

open Lean

namespace Taxis.Db

private structure ActorRow where
  id : ActorId
  email : String
  displayName : String
  githubId : Option String
  admin : Bool
  bot : Bool
deriving SQLite.Row, Inhabited

private def actorGroups (db : Conn) (id : ActorId) : IO (Array GroupId) := do
  (← db query!"SELECT group_id FROM actor_groups WHERE actor_id = {id} ORDER BY group_id" as GroupId).toArray

private def ActorRow.toActor (r : ActorRow) (db : Conn) : IO Actor := do
  let groups ← actorGroups db r.id
  pure { id := r.id, email := r.email, displayName := r.displayName, groups := groups,
         githubId := r.githubId, admin := r.admin, bot := r.bot }

private def setActorGroups (db : Conn) (id : ActorId) (groups : Array GroupId) : IO Unit := do
  db exec!"DELETE FROM actor_groups WHERE actor_id = {id}"
  for g in groups do
    db exec!"INSERT OR IGNORE INTO actor_groups (actor_id, group_id) VALUES ({id}, {g})"

/-- Fetch an actor by id. -/
def getActor (db : Conn) (id : ActorId) : IO (Option Actor) := do
  let rows ← (← db query!"SELECT id, email, display_name, github_id, admin, bot FROM actors WHERE id = {id}" as ActorRow).toArray
  match rows[0]? with
  | none => pure none
  | some r => some <$> r.toActor db

/-- Fetch an actor by their linked GitHub user id. -/
def getActorByGithubId (db : Conn) (id : String) : IO (Option Actor) := do
  let rows ← (← db query!"SELECT id, email, display_name, github_id, admin, bot FROM actors WHERE github_id = {id}" as ActorRow).toArray
  match rows[0]? with
  | none => pure none
  | some r => some <$> r.toActor db

/-- Fetch an actor by email address. -/
def getActorByEmail (db : Conn) (email : String) : IO (Option Actor) := do
  let rows ← (← db query!"SELECT id, email, display_name, github_id, admin, bot FROM actors WHERE email = {email}" as ActorRow).toArray
  match rows[0]? with
  | none => pure none
  | some r => some <$> r.toActor db

/-- The actor whose email is `email` ignoring ASCII case — the comparison an email address from a
    sign-in provider is matched under, since providers do not preserve the case it was registered
    in. The lowest id wins if several differ only by case. -/
def getActorByEmailIgnoringCase (db : Conn) (email : String) : IO (Option Actor) := do
  let rows ← (← db query!"SELECT id, email, display_name, github_id, admin, bot FROM actors
    WHERE lower(email) = lower({email}) ORDER BY id LIMIT 1" as ActorRow).toArray
  match rows[0]? with
  | none => pure none
  | some r => some <$> r.toActor db

/-- Link a GitHub user id to an existing actor. -/
def linkGithubId (db : Conn) (id : ActorId) (githubId : String) : IO Unit := do
  db exec!"UPDATE actors SET github_id = {githubId} WHERE id = {id}"

/-- All actors, ordered by id. -/
def listActors (db : Conn) : IO (Array Actor) := do
  let rows ← (← db query!"SELECT id, email, display_name, github_id, admin, bot FROM actors ORDER BY id" as ActorRow).toArray
  rows.mapM (·.toActor db)

/-- Create an actor with its group memberships. -/
def createActor (db : Conn) (input : ActorInput) : IO Actor :=
  withTransaction db do
    let rows ← (← db query!"INSERT INTO actors (email, display_name, github_id, admin, bot)
      VALUES ({input.email}, {input.displayName}, {input.githubId}, {input.admin}, {input.bot})
      RETURNING id, email, display_name, github_id, admin, bot" as ActorRow).toArray
    let r := rows[0]!
    setActorGroups db r.id input.groups
    r.toActor db

/-- Update an actor; absent fields are unchanged. Returns `none` if it does not exist. -/
def updateActor (db : Conn) (id : ActorId) (upd : ActorUpdate) : IO (Option Actor) :=
  withTransaction db do
    match ← getActor db id with
    | none => pure none
    | some a =>
      let email := upd.email.getD a.email
      let displayName := upd.displayName.getD a.displayName
      let githubId := match upd.githubId with | some s => some s | none => a.githubId
      let admin := upd.admin.getD a.admin
      let bot := upd.bot.getD a.bot
      db exec!"UPDATE actors SET email = {email}, display_name = {displayName}, github_id = {githubId}, admin = {admin}, bot = {bot} WHERE id = {id}"
      if let some gs := upd.groups then setActorGroups db id gs
      getActor db id

/-- Set an actor's admin flag (used to bootstrap admins from configuration). -/
def setActorAdmin (db : Conn) (id : ActorId) (admin : Bool) : IO Unit := do
  db exec!"UPDATE actors SET admin = {admin} WHERE id = {id}"

/-- Delete an actor. Returns whether a row was removed. -/
def deleteActor (db : Conn) (id : ActorId) : IO Bool := do
  let removed ← (← db query!"DELETE FROM actors WHERE id = {id} RETURNING id" as ActorId).toArray
  pure !removed.isEmpty

end Taxis.Db
