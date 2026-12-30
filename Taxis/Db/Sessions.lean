import Taxis.Db.Connection
import Taxis.Db.Actors
import Taxis.Crypto

/-!
# Session repository

Opaque session tokens map to an actor with an expiry. Lookups only return non-expired sessions.

Only the SHA-256 digest of a token is stored, as for API tokens: the `id` column holds
`Crypto.sha256Hex token`, so a copy of the database does not hold anything a browser could present.
Every function here takes the token itself and hashes it.
-/

open Lean

namespace Taxis.Db

/-- What a session is stored under: the digest of its token. -/
def sessionKey (token : String) : String := Crypto.sha256Hex token

/-- Create a session for `actorId` valid for `ttlSeconds`, for `token` (stored hashed). -/
def createSession (db : Conn) (token : String) (actorId : ActorId) (ttlSeconds : Int64) : IO Unit := do
  let key := sessionKey token
  db exec!"INSERT INTO sessions (id, actor_id, expires_at) VALUES ({key}, {actorId}, unixepoch() + {ttlSeconds})"

/-- Resolve the actor for a live (non-expired) session token. -/
def sessionActor (db : Conn) (token : String) : IO (Option Actor) := do
  let key := sessionKey token
  let ids ← (← db query!"SELECT actor_id FROM sessions WHERE id = {key} AND expires_at > unixepoch()" as ActorId).toArray
  match ids[0]? with
  | none => pure none
  | some id => getActor db id

/-- Delete a session (logout). -/
def deleteSession (db : Conn) (token : String) : IO Unit := do
  let key := sessionKey token
  db exec!"DELETE FROM sessions WHERE id = {key}"

/-- Remove all expired sessions. -/
def pruneSessions (db : Conn) : IO Unit := do
  db exec!"DELETE FROM sessions WHERE expires_at <= unixepoch()"

end Taxis.Db
