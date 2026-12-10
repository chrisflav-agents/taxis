import Taxis.Domain.Ids

/-!
# Actors and groups

An actor is someone assigned to or responsible for an issue (a human or a bot). Only actors with
a linked Google (`googleSub`) or GitHub (`githubId`) account can authenticate against the
backend. A group is a collection of actors used as a visibility/permission filter.
-/

open Lean

namespace Taxis

/-- A group of actors, used as a visibility filter. -/
structure Group where
  id : GroupId
  name : String
  description : Option String := none
deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- An actor: a human contributor or a bot. -/
structure Actor where
  id : ActorId
  email : String
  displayName : String
  groups : Array GroupId := #[]
  /-- Google `sub` claim of the linked account, if any. `none` ⇒ cannot authenticate via Google. -/
  googleSub : Option String := none
  /-- GitHub user id of the linked account, if any. `none` ⇒ cannot authenticate via GitHub. -/
  githubId : Option String := none
  /-- Administrators may manage actors, groups, labels, and run imports. -/
  admin : Bool := false
  /-- Whether this actor is a bot (rendered with a bot marker wherever the name is shown). -/
  bot : Bool := false
deriving Repr, BEq, Inhabited, ToJson

/-- Decoding tolerates a reduced record (see `Actor.viewFor`): what a reader was not shown comes
    back empty — `email` as `""`, no groups, not an admin. -/
instance : FromJson Actor where
  fromJson? j := do pure {
    id := ← jsonField? j "id"
    email := ← jsonFieldD? j "email" ""
    displayName := ← jsonField? j "displayName"
    groups := ← jsonFieldD? j "groups" #[]
    googleSub := ← jsonFieldOpt? j "googleSub"
    githubId := ← jsonFieldOpt? j "githubId"
    admin := ← jsonFieldD? j "admin" false
    bot := ← jsonFieldD? j "bot" false }

/-- Actor `a` as `reader` may see it, wherever an actor record leaves the server other than as the
    reader's own session.

    - Anonymous readers (`none`) see only `id`, `displayName` and `bot` — enough to put a name on
      an assignee or a comment author on a public instance, and nothing that identifies a person
      beyond it: no email, no linked provider accounts, no group membership.
    - A signed-in actor also sees `email`, `groups` and `admin`: assignment pickers and the CLI's
      `actor list` address people by email.
    - The linked provider ids (`googleSub`, `githubId`) are shown only to administrators and to the
      actor themself. -/
def Actor.viewFor (reader : Option Actor) (a : Actor) : Json :=
  let pub : List (String × Json) :=
    [("id", toJson a.id), ("displayName", toJson a.displayName), ("bot", toJson a.bot)]
  match reader with
  | none => Json.mkObj pub
  | some r =>
    if r.admin || r.id == a.id then toJson a
    else Json.mkObj (pub ++ [("email", toJson a.email), ("groups", toJson a.groups),
      ("admin", toJson a.admin)])

end Taxis
