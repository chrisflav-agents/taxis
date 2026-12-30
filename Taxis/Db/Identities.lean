import Taxis.Db.Connection
import Taxis.Db.Actors

/-!
# OpenID Connect identities and sign-ins under way

An identity is a provider's `(issuer, subject)` pair, linked to one actor; an actor may have any
number. `signInIdentity` is the one place that decides which actor a verified ID token signs in
as, so the rules — an identity seen before wins, linking by email only when the provider vouches
for the address and the configuration allows it, otherwise a new actor — live in one function the
test suite can call directly.

`oidc_logins` holds what a callback must check for each sign-in started: the nonce, the PKCE
verifier, the hash of the browser-binding cookie, and the actor to link to when the sign-in is a
"link another account" rather than a sign-in. Rows are consumed by the callback, and outlive
`loginTtl` in no case.
-/

open Lean

namespace Taxis.Db

private structure IdentityRow where
  actorId : ActorId
  provider : String
  issuer : String
  subject : String
  email : Option String
  createdAt : Timestamp
  lastUsedAt : Option Timestamp
deriving SQLite.Row, Inhabited

private def IdentityRow.toIdentity (r : IdentityRow) : Identity :=
  { actorId := r.actorId, provider := r.provider, issuer := r.issuer, subject := r.subject,
    email := r.email, createdAt := r.createdAt, lastUsedAt := r.lastUsedAt }

/-- The identity `(issuer, subject)`, if it is linked to an actor. -/
def getIdentity (db : Conn) (issuer subject : String) : IO (Option Identity) := do
  let rows ← (← db query!"SELECT actor_id, provider, issuer, subject, email, created_at, last_used_at
    FROM actor_identities WHERE issuer = {issuer} AND subject = {subject}" as IdentityRow).toArray
  pure (rows[0]?.map IdentityRow.toIdentity)

/-- An actor's linked identities, oldest first. -/
def listIdentities (db : Conn) (actorId : ActorId) : IO (Array Identity) := do
  let rows ← (← db query!"SELECT actor_id, provider, issuer, subject, email, created_at, last_used_at
    FROM actor_identities WHERE actor_id = {actorId} ORDER BY created_at, issuer, subject" as IdentityRow).toArray
  pure (rows.map IdentityRow.toIdentity)

/-- Link `(issuer, subject)` to an actor. -/
def linkIdentity (db : Conn) (actorId : ActorId) (provider issuer subject : String)
    (email : Option String) : IO Unit := do
  db exec!"INSERT INTO actor_identities (issuer, subject, actor_id, provider, email, last_used_at)
    VALUES ({issuer}, {subject}, {actorId}, {provider}, {email}, unixepoch())"

/-- Unlink one of an actor's identities. Returns whether it was linked to that actor. -/
def unlinkIdentity (db : Conn) (actorId : ActorId) (issuer subject : String) : IO Bool := do
  let removed ← (← db query!"DELETE FROM actor_identities
    WHERE actor_id = {actorId} AND issuer = {issuer} AND subject = {subject} RETURNING actor_id" as ActorId).toArray
  pure !removed.isEmpty

/-- What a verified ID token says about who signed in. -/
structure SignInClaims where
  /-- The configured provider name. -/
  provider : String
  issuer : String
  subject : String
  email : Option String := none
  emailVerified : Bool := false
  name : Option String := none

/-- How `signInIdentity` arrived at its actor. -/
inductive SignInOutcome where
  /-- The identity was linked already. -/
  | known
  /-- Newly linked to an existing actor: by verified email, or to the signed-in actor that asked. -/
  | linked
  /-- A new actor, created for this identity. -/
  | created
deriving Repr, BEq, Inhabited

/-- The actor a verified sign-in is for, linking or creating as the rules say:

    1. An identity linked before signs in as its actor. When the sign-in was started to link an
       account to `linkTo`, an identity already linked to *another* actor is refused: moving it
       would take it away from someone.
    2. `linkTo` set: the identity is linked to that actor.
    3. Past this point the provider's email must be marked verified (`email_verified: true`). A
       provider that releases no address, or an unverified one, cannot create or match an actor
       (every actor has an address); the error says to ask for the `email` scope.
    4. An actor with the same email (ignoring case) exists: linked to it only if the provider is configured to
       allow it (`linkVerifiedEmail`). Otherwise refused, since the address belongs to someone who
       has not proved to be this person.
    5. Otherwise a new actor, named by the provider's name for the person. -/
def signInIdentity (db : Conn) (c : SignInClaims) (linkVerifiedEmail : Bool)
    (linkTo : Option ActorId := none) : IO (Except String (Actor × SignInOutcome)) :=
  withTransaction db do
    match ← getIdentity db c.issuer c.subject with
    | some ident =>
      if let some target := linkTo then
        if target != ident.actorId then
          return .error "this account is already linked to another taxis actor"
      db exec!"UPDATE actor_identities SET last_used_at = unixepoch(), email = coalesce({c.email}, email)
        WHERE issuer = {c.issuer} AND subject = {c.subject}"
      match ← getActor db ident.actorId with
      | some a => return .ok (a, .known)
      | none => return .error "the linked actor no longer exists"
    | none =>
      if let some target := linkTo then
        match ← getActor db target with
        | none => return .error "the actor to link to no longer exists"
        | some a =>
          linkIdentity db a.id c.provider c.issuer c.subject c.email
          return .ok (a, .linked)
      let some email := c.email
        | return .error s!"{c.provider} did not release an email address, which a new taxis \
            account needs — configure the provider to grant the 'email' scope to this client"
      -- An unverified address is only a claim, and an actor carries its address for good: one made
      -- from a claim would squat the address of whoever really holds it.
      unless c.emailVerified do
        return .error s!"{c.provider} did not mark the address {email} as verified, so it cannot \
          be used to sign in to taxis"
      match ← getActorByEmailIgnoringCase db email with
      | some a =>
        if linkVerifiedEmail then
          linkIdentity db a.id c.provider c.issuer c.subject c.email
          return .ok (a, .linked)
        else
          return .error s!"an account with the address {email} already exists. Sign in the way \
            you did before and link {c.provider} from the account menu, or ask an administrator"
      | none =>
        -- Not `createActor`, which opens a transaction of its own and this is already in one.
        let ids ← (← db query!"INSERT INTO actors (email, display_name)
          VALUES ({email}, {c.name.getD email}) RETURNING id" as ActorId).toArray
        let some a ← getActor db ids[0]! | return .error "the new actor could not be read back"
        linkIdentity db a.id c.provider c.issuer c.subject c.email
        return .ok (a, .created)

/-! ## Sign-ins under way -/

/-- How long a started sign-in may take to come back, in seconds. -/
def loginTtl : Int64 := 600

/-- A sign-in under way, as the callback reads it back. -/
structure OidcLogin where
  provider : String
  nonce : String
  verifier : String
  /-- SHA-256 of the browser-binding cookie, hex. -/
  binding : String
  linkActorId : Option ActorId
deriving SQLite.Row, Inhabited, Repr

/-- The most sign-ins one client may have under way with one provider at once. Anyone can start
    one without signing in, so this is what stops one client from filling the table: past it, that
    client is refused until some of its sign-ins finish or expire, and nobody else notices. Room
    for an office or a campus behind one address to sign in together. -/
def maxPendingLoginsPerClient : Nat := 30

/-- The most sign-ins that may be under way at once, from everyone. Past it the oldest are dropped
    rather than new ones refused: a refusal here would let enough clients together lock everyone
    out of signing in, where dropping one costs only a sign-in that has been waiting longest for
    its callback — each is tied to one browser by its cookie, and lives `loginTtl` at most anyway. -/
def maxPendingLogins : Nat := 50000

/-- Record a sign-in under way, started by `client` (`Http.clientKey`), and forget the ones that
    have outlived `loginTtl` — and, past `maxPendingLogins`, the oldest. `false`, and nothing
    recorded, when `client` already has `maxPendingLoginsPerClient` under way with this provider. -/
def createOidcLogin (db : Conn) (state : String) (l : OidcLogin) (client : String)
    (perClient : Nat := maxPendingLoginsPerClient) (total : Nat := maxPendingLogins) : IO Bool := do
  db exec!"DELETE FROM oidc_logins WHERE created_at < unixepoch() - {loginTtl}"
  let mine ← (← db query!"SELECT COUNT(*) FROM oidc_logins
    WHERE client = {client} AND provider = {l.provider}" as Int64).toArray
  if ((mine[0]?.map (·.toNatClampNeg)).getD 0) ≥ perClient then return false
  db exec!"INSERT INTO oidc_logins (state, provider, nonce, verifier, binding, link_actor_id, client)
    VALUES ({state}, {l.provider}, {l.nonce}, {l.verifier}, {l.binding}, {l.linkActorId}, {client})"
  let keep : Int64 := total.toInt64
  db exec!"DELETE FROM oidc_logins WHERE rowid IN (SELECT rowid FROM oidc_logins
    ORDER BY created_at DESC, rowid DESC LIMIT -1 OFFSET {keep})"
  return true

/-- How many sign-ins are under way, expired ones not yet forgotten included. -/
def countOidcLogins (db : Conn) : IO Nat := do
  let rows ← (← db query!"SELECT COUNT(*) FROM oidc_logins" as Int64).toArray
  return (rows[0]?.map (·.toNatClampNeg)).getD 0

/-- Consume the sign-in under way for `state`: it is deleted whether or not it is still fresh, so
    a state is good for one callback at most. -/
def takeOidcLogin (db : Conn) (state : String) : IO (Option OidcLogin) := do
  let rows ← (← db query!"DELETE FROM oidc_logins WHERE state = {state}
    RETURNING provider, nonce, verifier, binding, link_actor_id, created_at >= unixepoch() - {loginTtl}"
    as (String × String × String × String × Option ActorId × Bool)).toArray
  match rows[0]? with
  | some (provider, nonce, verifier, binding, linkActorId, true) =>
    pure (some { provider, nonce, verifier, binding, linkActorId })
  | _ => pure none

end Taxis.Db
