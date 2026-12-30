import Taxis.Basic
import Taxis.Server.Router
import Taxis.Server.Auth
import Taxis.Server.Oidc
import Taxis.Server.OpenApi
import Taxis.Server.Mcp
import Taxis.Db
import Taxis.Repo
import Taxis.Plugins
import Taxis.Crypto
import Taxis.Checks.Engine
import Taxis.Server.Checks
import Taxis.Import

/-!
# Resource handlers and the routing table

One handler per REST operation plus `dispatch`, which maps `(method, path)` to a handler.
Handlers run in `ApiM` (`IO` + typed error channel).

Database access goes through one of two accessors, and which one is a correctness question rather
than a preference. `AppContext.dbM` takes the write connection's mutex, serialising against every
other write. `AppContext.readM` takes one of several read-only connections, so unrelated reads
proceed at the same time instead of queueing — and rejects anything that writes, because those
connections are opened read-only. A handler that reads and then writes uses `readM` for the lookup
and `dbM` for the change.
-/

open Std.Http Lean

namespace Taxis.Server

/-! ## Actors -/

/-- Every actor, each reduced to what `reader` may see of it (`Actor.viewFor`). -/
def listActorsH (ctx : AppContext) (reader : Option Actor) : ApiM ApiResponse := do
  ok (Json.arr ((← ctx.readM Db.listActors).map (Actor.viewFor reader)))

def createActorH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let input ← parseBody ActorInput req.body
  created (toJson (← ctx.dbM (Db.createActor · input)))

def getActorH (ctx : AppContext) (id : Int64) (reader : Option Actor) : ApiM ApiResponse := do
  match ← ctx.readM (Db.getActor · ⟨id⟩) with
  | some a => ok (Actor.viewFor reader a)
  | none => fail (.notFound s!"actor {id} not found")

def updateActorH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  let upd ← parseBody ActorUpdate req.body
  match ← ctx.dbM (Db.updateActor · ⟨id⟩ upd) with
  | some a => ok (toJson a)
  | none => fail (.notFound s!"actor {id} not found")

def deleteActorH (ctx : AppContext) (id : Int64) : ApiM ApiResponse := do
  if ← ctx.dbM (Db.deleteActor · ⟨id⟩) then
    ok (Json.mkObj [("deleted", true)])
  else fail (.notFound s!"actor {id} not found")

/-! ## Groups -/

def listGroupsH (ctx : AppContext) : ApiM ApiResponse := do
  ok (toJson (← ctx.readM Db.listGroups))

def createGroupH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let input ← parseBody GroupInput req.body
  created (toJson (← ctx.dbM (Db.createGroup · input)))

def getGroupH (ctx : AppContext) (id : Int64) : ApiM ApiResponse := do
  match ← ctx.readM (Db.getGroup · ⟨id⟩) with
  | some g => ok (toJson g)
  | none => fail (.notFound s!"group {id} not found")

/-- Whether this group is one of the ones `auth.readGroups` gates read access on.

    Those are matched by *name* at every startup, so renaming or deleting one locks the instance
    without saying so: the next start looks the name up, finds nothing, creates a fresh empty group
    and everybody but the administrators loses access. The configuration file is the wrong place to
    find that out from, so the two operations that would cause it are refused here instead. -/
private def isReadGroup (ctx : AppContext) (id : Int64) : Bool :=
  ctx.readGroupIds.any (·.val == id)

def updateGroupH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  let upd ← parseBody GroupUpdate req.body
  -- Only the name is load-bearing; the description is not what the group is looked up by, so it
  -- stays editable.
  if isReadGroup ctx id then
    if let some newName := upd.name then
      let current ← ctx.readM (Db.getGroup · ⟨id⟩)
      if current.map (·.name) != some newName then
        fail (.forbidden "this group controls read access (auth.readGroups) and cannot be renamed")
  match ← ctx.dbM (Db.updateGroup · ⟨id⟩ upd) with
  | some g => ok (toJson g)
  | none => fail (.notFound s!"group {id} not found")

def deleteGroupH (ctx : AppContext) (id : Int64) : ApiM ApiResponse := do
  if isReadGroup ctx id then
    fail (.forbidden "this group controls read access (auth.readGroups) and cannot be deleted")
  if ← ctx.dbM (Db.deleteGroup · ⟨id⟩) then
    ok (Json.mkObj [("deleted", true)])
  else fail (.notFound s!"group {id} not found")

/-! ## Labels -/

def listLabelsH (ctx : AppContext) : ApiM ApiResponse := do
  ok (toJson (← ctx.readM Db.listLabels))

def createLabelH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let input ← parseBody LabelInput req.body
  created (toJson (← ctx.dbM (Db.createLabel · input)))

def getLabelH (ctx : AppContext) (id : Int64) : ApiM ApiResponse := do
  match ← ctx.readM (Db.getLabel · ⟨id⟩) with
  | some l => ok (toJson l)
  | none => fail (.notFound s!"label {id} not found")

def updateLabelH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  let upd ← parseBody LabelUpdate req.body
  match ← ctx.dbM (Db.updateLabel · ⟨id⟩ upd) with
  | some l => ok (toJson l)
  | none => fail (.notFound s!"label {id} not found")

def deleteLabelH (ctx : AppContext) (id : Int64) : ApiM ApiResponse := do
  if ← ctx.dbM (Db.deleteLabel · ⟨id⟩) then
    ok (Json.mkObj [("deleted", true)])
  else fail (.notFound s!"label {id} not found")

/-! ## Issues -/

/-- An issue's *own* visibility rule, over its groups alone: visible if the set is empty (public)
    or the actor belongs to one of them.

    Not the whole rule. Visibility is inherited down the containment tree — an issue is visible
    only if every ancestor is too — so whether a reader may see an issue is decided in the database,
    where the ancestors are (`Db.issueVisible` for one issue, `Db.visibilitySql` for a list). This
    is the per-issue half of it, for callers that already hold the issue. -/
def visibleToGroups (actor : Option Actor) (visibility : Array GroupId) : Bool :=
  visibility.isEmpty ||
    (match actor with
     | none => false
     | some a => visibility.any (fun g => a.groups.contains g))

/-- Whether `issue`'s own visibility groups admit `actor`; see `visibleToGroups` for why that is
    not the whole answer. -/
def visibleTo (actor : Option Actor) (issue : Issue) : Bool :=
  visibleToGroups actor issue.visibility

/-- Remove keys from a JSON object, leaving anything else untouched. -/
private def dropKeys (keys : List String) : Json → Json
  | .obj m => .obj (keys.foldl (fun m k => m.erase k) m)
  | j => j

/-- The fields `?summary=1` drops from list rows: the two large free-text bodies, which no list
    column renders. They dominate the payload — descriptions alone are roughly 70% of it — so a
    list view that asks for a summary transfers a small fraction of the bytes. -/
private def summaryDroppedFields : List String := ["description", "goal"]

/-- The default and largest page `GET /issues` answers. A client after more pages through with
    `offset`; a full page says where the next one starts in `X-Next-Offset`. -/
def issueListMaxLimit : Nat := 1000

/-- `resp` with `X-Next-Offset` set when it answered a full page of `limit` rows from `offset`, so a
    client can tell a page cut short by the cap from the end of the list. -/
private def withNextOffset (resp : ApiResponse) (rows offset limit : Nat) : ApiResponse :=
  if limit > 0 && rows ≥ limit then
    { resp with headers := resp.headers.push ("X-Next-Offset", toString (offset + rows)) }
  else resp

def listIssuesH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let state := (req.query "state").bind IssueState.ofString?
  let labelId := (req.query "label").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : LabelId))
  let q := req.query "q"
  let assignee := (req.query "assignee").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : ActorId))
  let parent := (req.query "parent").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : IssueId))
  let limit := min issueListMaxLimit ((req.query "limit").bind (·.toNat?) |>.getD issueListMaxLimit)
  let offset := (req.query "offset").bind (·.toNat?) |>.getD 0
  -- Filtered in SQL, before `limit`/`offset` apply, so a page is short only at the end.
  let visible ← ctx.readM (fun db =>
    Db.listIssues db (req.actor.map (·.groups)) state labelId q assignee parent (some limit) offset)
  let resp ← if req.query "summary" == some "1" then
      ok (Json.arr (visible.map (fun i => dropKeys summaryDroppedFields (toJson i))))
    else
      ok (toJson visible)
  pure (withNextOffset resp visible.size offset limit)

/-- One page of the issue list.

    Separate from `GET /issues` rather than a mode of it: that endpoint returns a bare array and is
    what the MCP tools, the OpenAPI spec and any script anyone has written read, and none of them
    should have to learn a new response shape to keep working. This one answers
    `{issues, nextCursor, total}` and is free to carry only what a list row draws.

    Paging happens over `(updated_at, id)` rather than by offset, and the visibility filter runs in
    SQL rather than over the result — see the note in `Db.listIssuePage` for why both are necessary
    rather than merely tidier. -/
def issuePageH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let state := (req.query "state").bind IssueState.ofString?
  let labelId := (req.query "label").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : LabelId))
  let assignee := (req.query "assignee").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : ActorId))
  let parent := (req.query "parent").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : IssueId))
  -- `?parent=none` asks for the roots of the containment tree, which no issue-id value can express.
  let topLevelOnly := req.query "parent" == some "none"
  let q := (req.query "q").filter (!·.trimAscii.isEmpty)
  let sort := (req.query "sort").bind Db.IssueSort.ofString? |>.getD .updated
  -- Bounded so one request cannot ask for the whole tracker and undo the point of paging.
  let limit := min 500 ((req.query "limit").bind (·.toNat?) |>.getD 100)
  let cursor := (req.query "cursor").bind Db.IssueCursor.decode?
  let groups := req.actor.map (·.groups)
  let page ← ctx.readM (fun db =>
    Db.listIssuePage db state labelId q assignee parent topLevelOnly groups sort limit cursor
      cursor.isNone)
  ok (Json.mkObj [
    ("issues", toJson page.rows),
    ("nextCursor", match page.nextCursor with | some c => Json.str c.encode | none => Json.null),
    ("total", match page.total with | some t => toJson t | none => Json.null),
    ("stateCounts", match page.stateCounts with | some c => toJson c | none => Json.null)])

/-- The default and maximum number of matches a search of the index returns. A picker shows a
    dozen rows and nobody scrolls a thousand; past this the answer is "type more", not "send
    more". -/
private def indexSearchLimit : Nat := 50
private def indexSearchMaxLimit : Nat := 200
/-- The most an unfiltered read of the index answers at once; a client walking the whole tracker
    pages with `offset` (`X-Next-Offset` says where the next page starts). -/
private def indexMaxLimit : Nat := 5000
/-- The most ids one `?ids=` may name. -/
private def indexIdsLimit : Nat := 1000

/-- The lightweight issue index: what it takes to *name* an issue (`id`, `title`, `parent`), for
    the breadcrumb trails, the pickers and the `#123` references that need nothing else.

    `?ids=1,2,3` names a known handful; `?q=…` searches the tracker for a picker; unfiltered it
    still returns everything, which is a deliberate walk rather than a page load. Nothing on the
    critical path of a page reads it unfiltered — that is what made it the largest thing a page
    load transferred, at 140 KB gzipped on a ten-thousand-issue tracker, on every route. -/
def issueIndexH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let ids := (req.query "ids").map fun s =>
    ((s.splitOn ",").filterMap (fun p => p.trimAscii.toString.toInt?)).toArray.map
      (fun n => (⟨Int64.ofInt n⟩ : IssueId))
  let q := (req.query "q").filter (!·.trimAscii.isEmpty)
  if let some is := ids then
    if is.size > indexIdsLimit then
      fail (.badRequest s!"too many ids: {is.size} (at most {indexIdsLimit} per request)")
  -- A search is capped tightly whether or not the caller thought to ask for a cap; an unfiltered
  -- read more loosely, because that is a client walking the tracker deliberately rather than
  -- drawing a page — but in pages, rather than all of it in one response.
  let limit := match (req.query "limit").bind (·.toNat?), q with
    | some n, some _ => min indexSearchMaxLimit n
    | none, some _ => indexSearchLimit
    | some n, none => min indexMaxLimit n
    | none, none => indexMaxLimit
  let offset := (req.query "offset").bind (·.toNat?) |>.getD 0
  let entries ← ctx.readM (Db.listIssueIndex · (req.actor.map (·.groups)) ids q (some limit) offset)
  pure (withNextOffset (← ok (toJson entries)) entries.size offset limit)

/-- A repository reference as a client needs it: which forge, and which repository on it.

    Deliberately not the URL the reference was written as. That one is a pull request when the
    reference came off a `github-pr` artifact and an `scp`-style address when it came off a
    manifest, so it is not a link to the repository — and a client that wants one builds it from
    these three, which is what the pull-request linkifier does. -/
private def repoRefJson (r : Repo.RepoRef) : Json :=
  Json.mkObj [("host", r.host), ("owner", r.owner), ("name", r.name)]

/-- How many issues one call may ask about. Unlike the naming index — which answers a row per id
    out of one statement — each id here costs a walk up its parent chain, reading the artifacts of
    every issue on it, so the cost is bounded here rather than left to the caller. Clients batch
    below this. -/
private def repoIdsLimit : Nat := 100

/-- Which repository each of `?ids=1,2,3` is about: the one named by an artifact of the issue
    itself, or — failing that — by an artifact of its nearest visible ancestor that names one
    (`Repo.issueRepo?`).

    Its own endpoint rather than a field on the issue: what needs it is prose, and only prose that
    actually contains a reference scoped to a repository. A page whose text carries no `PR#123`
    never asks, which is the same bargain `/issues/index` strikes for the names behind `#123`.

    Ids naming an issue the reader may not see are simply absent from the answer, exactly as they
    are from the naming index. -/
def issueReposH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let ids := ((((req.query "ids").getD "").splitOn ",").filterMap
    (fun p => p.trimAscii.toString.toInt?)).toArray.map (fun n => (⟨Int64.ofInt n⟩ : IssueId))
  -- Refused rather than truncated: a short answer is indistinguishable from "those issues have no
  -- repository", and silently answering a different question than the one asked is how a caller
  -- ends up rendering a reference as plain text and never learning why.
  if ids.size > repoIdsLimit then
    fail (.badRequest s!"too many ids: {ids.size} (at most {repoIdsLimit} per request)")
  let groups := req.actor.map (·.groups)
  let entries ← ctx.readM fun db => do
    let visible ← Db.listIssueIndex db groups (some ids)
    -- Each of these just passed the visibility filter, so the chain above it is read without it.
    visible.mapM fun e => do
      let repo ← Repo.visibleIssueRepo? db e.id
      pure (Json.mkObj [("issue", toJson e.id), ("repo", (repo.map repoRefJson).getD Json.null)])
  ok (Json.arr entries)

/-- A non-admin actor may only restrict visibility to groups they belong to. -/
private def ensureVisibilityAllowed (actor : Actor) (vis : Array GroupId) : ApiM Unit := do
  unless actor.admin do
    for g in vis do
      unless actor.groups.contains g do
        fail (.forbidden "you can only restrict visibility to groups you belong to")

/-- Fail with `404` unless issue `id` exists and `actor` may see it (inheritance included).

    For the writes. An issue hidden from a reader is one they cannot change either: most writes
    answer with what they changed, so a write that went through would read the issue back to
    them, and one refused with anything but `404` would confirm the issue exists. -/
private def ensureIssueVisible (ctx : AppContext) (id : IssueId) (actor : Option Actor) :
    ApiM Unit := do
  unless ← ctx.readM (Db.issueVisible · id (actor.map (·.groups))) do
    fail (.notFound s!"issue {id.val} not found")

/-- `ensureIssueVisible` for something attached to an issue — an artifact, a check, a comment —
    found by its own id. `what` names it in the `404`, which is the same one a missing id gets. A
    missing attachment passes, for the handler to report the way it always has. -/
private def ensureAttachedVisible (ctx : AppContext) (issueOf : Db.Conn → IO (Option IssueId))
    (actor : Option Actor) (what : String) : ApiM Unit := do
  let visible ← ctx.readM fun db => do
    match ← issueOf db with
    | some i => Db.issueVisible db i (actor.map (·.groups))
    | none => pure true
  unless visible do fail (.notFound s!"{what} not found")

/-- A new issue may only be filed under a parent its creator can see: filing under a hidden one
    would hide the new issue from its own creator, and the refusal must not differ from the one an
    absent parent gets. -/
private def ensureParentVisible (ctx : AppContext) (parent : Option IssueId) (actor : Option Actor) :
    ApiM Unit := do
  if let some p := parent then
    unless ← ctx.readM (Db.issueVisible · p (actor.map (·.groups))) do
      fail (.unprocessable s!"parent issue {p.val} not found")

/-- An issue may only be made to depend on issues its editor can see, refused with the same error
    a missing id gets (`Db.setDependencies`): accepting a hidden id where a missing one is refused
    would answer whether an issue exists. Ids in `kept` — the dependencies the issue already has —
    pass unchecked, so an edit that sends back the whole set does not fail over one that someone
    else, who can see it, recorded. -/
private def ensureDependenciesVisible (ctx : AppContext) (deps : Array IssueId)
    (actor : Option Actor) (kept : Array IssueId := #[]) : ApiM Unit := do
  let added := deps.filter fun d => !kept.any (·.val == d.val)
  if added.isEmpty then return
  let hidden ← ctx.readM fun db =>
    added.findM? fun d => do pure !(← Db.issueVisible db d (actor.map (·.groups)))
  if let some d := hidden then
    fail (.unprocessable s!"dependency issue {d.val} not found")

def createIssueH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let input ← parseBody IssueInput req.body
  if let some actor := req.actor then ensureVisibilityAllowed actor input.visibility
  ensureParentVisible ctx input.parent req.actor
  ensureDependenciesVisible ctx input.dependencies req.actor
  let creatorId := req.actor.map (·.id)
  created (toJson (← ctx.dbM (Db.createIssue · input creatorId)))

/-- Enrich an artifact attached to issue `issueId` with its plugin-defined display (label + optional
    link). `db` is only read from. -/
def toArtifactView (db : Db.Conn) (issueId : IssueId) (a : Artifact) : IO ArtifactView := do
  let display ← match ← Plugins.artifactHandler? a.kind with
    | some h => h.renderOn db issueId a.payload
    | none => pure { label := a.payload.compress }
  pure { id := a.id, kind := a.kind, payload := a.payload, display }

/-- Assemble the expanded detail view of an issue.

    The ancestor chain and the sibling neighbours are part of the response because the page draws
    them: leaving them out is what made every issue page fetch a naming index of the entire
    tracker, and both are bounded — a chain is a handful of rows and the neighbours are two. -/
private def loadDetail (db : Db.Conn) (id : IssueId) (actor : Option Actor) : IO (Option IssueDetail) := do
  let groups := actor.map (·.groups)
  -- Hidden issues — restricted themselves, or filed under something restricted — are absent, as
  -- if they did not exist. Checked before anything is read, so nothing below runs for them.
  unless ← Db.issueVisible db id groups do return none
  match ← Db.getIssue db id with
  | none => pure none
  | some issue =>
    let actorId := actor.map (·.id)
    let assignedActors ← issue.assignees.filterMapM (Db.getActor db ·)
    let issueLabels ← issue.labels.filterMapM (Db.getLabel db ·)
    let attachedArtifacts ← (← Db.issueArtifacts db id).mapM (toArtifactView db id)
    let attachedChecks ← Db.issueChecks db id
    let comments ← Db.issueComments db id
    let events ← Db.issueEvents db id
    let participating ← match actorId with
      | some a => Db.isParticipant db id a
      | none => pure false
    let reviewRequests ← Db.issueReviewRequests db id
    let ancestors ← Db.issueAncestors db id groups
    let siblings ← Db.issueSiblings db id issue.parent groups
    pure (some { issue, assignedActors, issueLabels, attachedArtifacts, attachedChecks, comments,
                 events, participating, reviewRequests, ancestors, siblings })

def getIssueH (ctx : AppContext) (id : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  match ← ctx.readM (loadDetail · ⟨id⟩ actor) with
  -- The embedded assignees are reduced like `/actors` is: an anonymous reader gets names, not emails.
  -- Checks show no credentials (`Plugins.checkView`).
  | some d =>
    let checks ← liftIO (d.attachedChecks.mapM Plugins.checkView)
    ok ((toJson d).setObjVal! "assignedActors"
      (Json.arr (d.assignedActors.map (Actor.viewFor actor))) |>.setObjVal! "attachedChecks" (Json.arr checks))
  | none => fail (.notFound s!"issue {id} not found")

/-- The containment path above an issue, root first, excluding the issue itself.

    Its own route as well as a field on the detail response, because the issue list needs it for an
    issue it is not otherwise reading: filtered to one parent's children, the trail names the chain
    down to that parent. Empty for an issue the reader may not see. -/
def issueAncestorsH (ctx : AppContext) (id : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  ok (toJson (← ctx.readM (Db.issueAncestors · ⟨id⟩ (actor.map (·.groups)))))

/-- Issue #3: an issue may not be marked completed while it has non-passing checks, unless an
    admin bypasses it. -/
private def ensureChecksAllowCompletion (ctx : AppContext) (id : Int64) (req : Req) : ApiM Unit := do
  let isAdmin := req.actor.map (·.admin) |>.getD false
  unless isAdmin do
    let checks ← ctx.readM (Db.issueChecks · ⟨id⟩)
    let failing := checks.filter (·.status != .passing)
    unless failing.isEmpty do
      let kinds := ", ".intercalate (failing.toList.map (·.kind))
      fail (.unprocessable s!"cannot mark completed: {failing.size} check(s) not passing ({kinds})")

def updateIssueH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureIssueVisible ctx ⟨id⟩ req.actor
  let upd ← parseBody IssueUpdate req.body
  if let some p := upd.parent then ensureParentVisible ctx p req.actor
  if let some ds := upd.dependencies then
    let kept ← ctx.readM fun db => do
      pure ((← Db.getIssue db ⟨id⟩).map (·.dependencies) |>.getD #[])
    ensureDependenciesVisible ctx ds req.actor kept
  match req.actor, upd.visibility with
  | some actor, some vis => ensureVisibilityAllowed actor vis
  | _, _ => pure ()
  if upd.state == some .completed then
    ensureChecksAllowCompletion ctx id req
  match ← ctx.dbM (Db.updateIssue · ⟨id⟩ upd (req.actor.map (·.id))) with
  | some i => ok (toJson i)
  | none => fail (.notFound s!"issue {id} not found")

def deleteIssueH (ctx : AppContext) (id : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  ensureIssueVisible ctx ⟨id⟩ actor
  if ← ctx.dbM (Db.deleteIssue · ⟨id⟩) then
    ok (Json.mkObj [("deleted", true)])
  else fail (.notFound s!"issue {id} not found")

/-- Run `act` only if issue `id` exists and `actor` may see it (inheritance included); `none`
    otherwise. What every read of something hanging off one issue — its history, comments,
    checks — goes through, so a hidden issue's attachments are as absent as the issue itself. -/
private def readIfVisible (db : Db.Conn) (id : IssueId) (actor : Option Actor) (act : Db.Conn → IO α) :
    IO (Option α) := do
  if ← Db.issueVisible db id (actor.map (·.groups)) then some <$> act db else pure none

/-- The recorded history (audit trail) of an issue, oldest first. Only returned for a visible
    issue, so hidden issues do not leak their activity. -/
def listEventsH (ctx : AppContext) (id : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  match ← ctx.readM (readIfVisible · ⟨id⟩ actor (Db.issueEvents · ⟨id⟩)) with
  | some events => ok (toJson events)
  | none => fail (.notFound s!"issue {id} not found")

/-! ## Artifacts -/

def createArtifactH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  ensureIssueVisible ctx ⟨issueId⟩ req.actor
  let input ← parseBody ArtifactInput req.body
  let (h, label) ← match ← liftIO (Plugins.artifactHandler? input.kind) with
    | none => fail (.unprocessable s!"unknown artifact kind '{input.kind}'")
    | some h => match ← liftIO (h.validate input.payload) with
      | .error e => fail (.unprocessable s!"invalid {input.kind} payload: {e}")
      | .ok _ => pure (h, (← liftIO (h.render input.payload)).label)
  let actorId := req.actor.map (·.id)
  match ← ctx.dbM (fun db => do
      match ← Db.getIssue db ⟨issueId⟩ with
      | none => pure none
      | some _ =>
        match ← h.claim db ⟨issueId⟩ req.actor input.payload with
        | .error e => pure (some (Except.error e))
        | .ok () =>
          let a ← Db.createArtifact db ⟨issueId⟩ input
          Db.recordEvent db ⟨issueId⟩ actorId "artifact_added"
            (Json.mkObj [("kind", input.kind), ("label", label)])
          pure (some (Except.ok a))) with
  | some (.ok a) => created (toJson (← ctx.readM (toArtifactView · ⟨issueId⟩ a)))
  | some (.error e) => fail (.unprocessable s!"invalid {input.kind} payload: {e}")
  | none => fail (.notFound s!"issue {issueId} not found")

/-- Edit an attached artifact's payload. The kind stays as it is (see `Db.updateArtifactPayload`),
    so the body needs only the new payload — but a body that repeats the kind is accepted as long
    as it agrees, which is what a client round-tripping the artifact will send. -/
def updateArtifactH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (Db.artifactIssue · ⟨id⟩) req.actor s!"artifact {id}"
  match ← ctx.dbM (Db.getArtifact · ⟨id⟩) with
  | none => fail (.notFound s!"artifact {id} not found")
  | some art =>
    let body ← parseJsonBody req.body
    match (body.getObjValAs? String "kind").toOption with
    | some k => if k != art.kind then
        fail (.unprocessable s!"an artifact's kind cannot be changed (it is '{art.kind}'); remove it and attach a new one")
    | none => pure ()
    let payload := (body.getObjVal? "payload").toOption.getD .null
    let (h, label) ← match ← liftIO (Plugins.artifactHandler? art.kind) with
      | none => fail (.unprocessable s!"unknown artifact kind '{art.kind}'")
      | some h => match ← liftIO (h.validate payload) with
        | .error e => fail (.unprocessable s!"invalid {art.kind} payload: {e}")
        | .ok _ => pure (h, (← liftIO (h.render payload)).label)
    let actorId := req.actor.map (·.id)
    match ← ctx.dbM (fun db => do
        match ← Db.artifactIssue db ⟨id⟩ with
        | none => pure none
        | some issueId =>
          match ← h.claim db issueId req.actor payload with
          | .error e => pure (some (Except.error e))
          | .ok () =>
            let updated ← Db.updateArtifactPayload db ⟨id⟩ payload
            if updated then
              Db.recordEvent db issueId actorId "artifact_updated"
                (Json.mkObj [("kind", art.kind), ("label", label)])
            pure (some (Except.ok (updated, issueId)))) with
    | some (.ok (true, issueId)) => ok (toJson (← ctx.readM (toArtifactView · issueId { art with payload })))
    | some (.error e) => fail (.unprocessable s!"invalid {art.kind} payload: {e}")
    | _ => fail (.notFound s!"artifact {id} not found")

def deleteArtifactH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (Db.artifactIssue · ⟨id⟩) req.actor s!"artifact {id}"
  let actorId := req.actor.map (·.id)
  match ← ctx.dbM (fun db => do
      match ← Db.getArtifact db ⟨id⟩, ← Db.artifactIssue db ⟨id⟩ with
      | some art, some issueId =>
        let removed ← Db.deleteArtifact db ⟨id⟩
        if removed then
          Db.recordEvent db issueId actorId "artifact_removed" (Json.mkObj [("kind", art.kind)])
        pure (some removed)
      | _, _ => pure none) with
  | some true => ok (Json.mkObj [("deleted", true)])
  | _ => fail (.notFound s!"artifact {id} not found")

/-! ## Checks -/

/-- A check as a response carries it: without the values of its secret config fields. -/
private def checkJson (c : Check) : ApiM Json := liftIO (Plugins.checkView c)

/-- The checks on an issue. Only for a visible issue, as with its history. -/
def listChecksH (ctx : AppContext) (issueId : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  match ← ctx.readM (readIfVisible · ⟨issueId⟩ actor (Db.issueChecks · ⟨issueId⟩)) with
  | some checks => ok (Json.arr (← checks.mapM checkJson))
  | none => fail (.notFound s!"issue {issueId} not found")

def createCheckH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  ensureIssueVisible ctx ⟨issueId⟩ req.actor
  let input ← parseBody CheckInput req.body
  match ← liftIO (Plugins.checkHandler? input.kind) with
  | none => fail (.unprocessable s!"unknown check kind '{input.kind}'")
  | some h => match h.validateConfig input.config with
    | .error e => fail (.unprocessable s!"invalid {input.kind} config: {e}")
    | .ok _ => pure ()
  let actorId := req.actor.map (·.id)
  match ← ctx.dbM (fun db => do
      match ← Db.getIssue db ⟨issueId⟩ with
      | none => pure none
      | some _ =>
        let c ← Db.createCheck db ⟨issueId⟩ input
        Db.recordEvent db ⟨issueId⟩ actorId "check_added" (Json.mkObj [("kind", input.kind)])
        pure (some c)) with
  | some c => created (← checkJson c)
  | none => fail (.notFound s!"issue {issueId} not found")

/-- Edit an attached check's config. As with artifacts the kind is fixed; the check goes back to
    `pending` because its stored result described the config it had before. A secret field the
    edit leaves out keeps its stored value (`Plugins.mergeSecretConfig`): the client was never
    sent it, so it cannot send it back — unless the edit changes a field the secret is bound to
    (e.g. the URL it is sent to), which needs the secret again. -/
def updateCheckH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (Db.checkIssue · ⟨id⟩) req.actor s!"check {id}"
  match ← ctx.dbM (Db.getCheck · ⟨id⟩) with
  | none => fail (.notFound s!"check {id} not found")
  | some chk =>
    let body ← parseJsonBody req.body
    match (body.getObjValAs? String "kind").toOption with
    | some k => if k != chk.kind then
        fail (.unprocessable s!"a check's kind cannot be changed (it is '{chk.kind}'); remove it and add a new one")
    | none => pure ()
    let incoming := (body.getObjVal? "config").toOption.getD .null
    let config ← match ← liftIO (Plugins.checkHandler? chk.kind) with
    | none => fail (.unprocessable s!"unknown check kind '{chk.kind}'")
    | some h =>
      let config ← match Plugins.mergeSecretConfig h chk.config incoming with
        | Except.ok c => pure c
        | Except.error e => fail (.unprocessable s!"invalid {chk.kind} config: {e}")
      match h.validateConfig config with
      | .error e => fail (.unprocessable s!"invalid {chk.kind} config: {e}")
      | .ok _ => pure config
    let actorId := req.actor.map (·.id)
    match ← ctx.dbM (fun db => do
        match ← Db.checkIssue db ⟨id⟩ with
        | none => pure none
        | some issueId =>
          let updated ← Db.updateCheckConfig db ⟨id⟩ config
          if updated then
            Db.recordEvent db issueId actorId "check_updated" (Json.mkObj [("kind", chk.kind)])
          pure (some updated)) with
    | some true => match ← ctx.dbM (Db.getCheck · ⟨id⟩) with
      | some c => ok (← checkJson c)
      | none => fail (.notFound s!"check {id} not found")
    | _ => fail (.notFound s!"check {id} not found")

def deleteCheckH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (Db.checkIssue · ⟨id⟩) req.actor s!"check {id}"
  let actorId := req.actor.map (·.id)
  match ← ctx.dbM (fun db => do
      match ← Db.getCheck db ⟨id⟩, ← Db.checkIssue db ⟨id⟩ with
      | some chk, some issueId =>
        let removed ← Db.deleteCheck db ⟨id⟩
        if removed then
          Db.recordEvent db issueId actorId "check_removed" (Json.mkObj [("kind", chk.kind)])
        pure (some removed)
      | _, _ => pure none) with
  | some true => ok (Json.mkObj [("deleted", true)])
  | _ => fail (.notFound s!"check {id} not found")

/-- Evaluate a check now and return its updated state. The evaluation runs outside the write
    mutex (`Server.runCheck`), so a slow endpoint holds up this request and no other. -/
def runCheckH (ctx : AppContext) (id : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (Db.checkIssue · ⟨id⟩) actor s!"check {id}"
  match ← liftIO (runCheck ctx ⟨id⟩) with
  | some c => ok (← checkJson c)
  | none => fail (.notFound s!"check {id} not found")

/-! ## Graph -/

/-- The most nodes `GET /graph` answers: the most recently updated visible issues, with
    `truncated: true` when there were more. -/
def graphNodeLimit : Nat := 20000

/-- Every visible issue as a graph node, with both edge relations carried on the nodes themselves.

    The graph view read `GET /issues?summary=1` instead of this, which is how it came to transfer
    340 KB gzipped at ten thousand issues to draw cards that show a number, a title, a state and
    optionally a label and an assignee. A node here carries that and the two relations the layout
    needs, and nothing else.

    The separate edge list is gone with it: `dependencies` on a node says the same thing, and
    saying it twice is bytes on a payload whose whole problem was its size. -/
def graphH (ctx : AppContext) (actor : Option Actor) : ApiM ApiResponse := do
  -- One more than is drawn, to say whether there was more.
  let nodes ← ctx.readM (Db.graphNodes · (actor.map (·.groups)) (some (graphNodeLimit + 1)))
  let truncated := nodes.size > graphNodeLimit
  ok (Json.mkObj [("nodes", toJson (nodes.extract 0 graphNodeLimit)), ("truncated", Json.bool truncated)])

/-! ## Repository graph -/

/-- The dependency graph over attached repositories: nodes are the repositories carried by
    `repository` artifacts, edges are dependency relations derived from their package manifests
    (see `Taxis.Repo.build`). `?external=1` additionally shows dependencies on repositories that
    nobody has attached. -/
def repoGraphH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let (issues, artifacts) ← ctx.readM (fun db => do
    let issues ← Db.listIssueIndex db (req.actor.map (·.groups))
    let artifacts ← Db.artifactsOfKind db "repository"
    pure (issues, artifacts))
  -- A repository enters the graph only through an issue the requester may see, so the graph
  -- can't disclose which repositories a restricted issue (or one filed under it) is about.
  let visible : Std.HashSet Int64 := issues.foldl (fun s i => s.insert i.id.val) {}
  let mine := artifacts.filter (fun (issueId, _) => visible.contains issueId.val)
  let external := match req.query "external" with
    | some v => v == "1" || v == "true"
    | none => false
  let graph ← liftIO (Repo.build ctx.config.repoDepsTtlSeconds external (Repo.collect mine))
  ok graph.toJson

/-- Drop the cached dependency resolutions, so the next graph build re-reads every manifest.
    Needed because the graph is derived from files that change outside the tracker. Admin-only:
    every manifest is then fetched again from the forges, for everyone. -/
def repoGraphRefreshH (req : Req) : ApiM ApiResponse := do
  unless (req.actor.map (·.admin) |>.getD false) do fail (.forbidden "admin privileges required")
  liftIO Repo.clearCache
  ok (Json.mkObj [("refreshed", true)])

/-! ## Import -/

private structure GithubImportReq where
  owner : String
  repo : String
  state : String := "open"
  /-- File newly-imported issues under this issue, so a whole synced repository lives under one
      root ("root issues serve as repository barriers"). -/
  parent : Option IssueId := none

private instance : FromJson GithubImportReq where
  fromJson? j := do pure {
    owner := ← jsonField? j "owner"
    repo := ← jsonField? j "repo"
    state := ← jsonFieldD? j "state" "open"
    parent := ← jsonFieldOpt? j "parent" }

private structure GdocImportReq where
  text : Option String := none
  docId : Option String := none
  accessToken : Option String := none

private instance : FromJson GdocImportReq where
  fromJson? j := do pure {
    text := ← jsonFieldOpt? j "text"
    docId := ← jsonFieldOpt? j "docId"
    accessToken := ← jsonFieldOpt? j "accessToken" }

/-- Import (or re-sync) GitHub issues: an issue already carrying a `github-issue` artifact for the
    same URL is updated in place (title/description/state) rather than duplicated, so running the
    same import again brings existing issues up to date instead of piling up copies. -/
def importGithubH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let r ← parseBody GithubImportReq req.body
  match ← liftIO (Import.fetchGithubIssues r.owner r.repo r.state) with
  | .error e => fail (.unprocessable s!"github import failed: {e}")
  | .ok items =>
    let creatorId := req.actor.map (·.id)
    let (createdIds, updatedIds) ← ctx.dbM (fun db => do
      let mut createdIds := #[]
      let mut updatedIds := #[]
      for it in items do
        let labelIds ← it.labelNames.mapM (Db.getOrCreateLabelByName db ·)
        match ← Db.findArtifactIssueByPayload db "github-issue" it.url with
        | some existingId =>
          let _ ← Db.updateIssue db existingId
            { title := some it.input.title, description := some it.input.description, state := some it.input.state }
          updatedIds := updatedIds.push existingId
        | none =>
          let issue ← Db.createIssue db { it.input with labels := labelIds, parent := r.parent } creatorId
          let _ ← Db.createArtifact db issue.id
            { kind := "github-issue", payload := Json.mkObj [("url", it.url), ("number", it.number)] }
          createdIds := createdIds.push issue.id
      pure (createdIds, updatedIds))
    created (Json.mkObj [
      ("imported", createdIds.size), ("updated", updatedIds.size),
      ("issueIds", toJson createdIds), ("updatedIssueIds", toJson updatedIds)])

def importGdocH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let r ← parseBody GdocImportReq req.body
  let text ← match r.text with
    | some t => pure t
    | none => match r.docId with
      | none => fail (.badRequest "provide 'text' or 'docId'")
      | some id =>
        let token ← match r.accessToken with
          | some t => pure t
          | none => match ← liftIO (IO.getEnv "GOOGLE_ACCESS_TOKEN") with
            | some t => pure t
            | none => fail (.badRequest "docId import requires 'accessToken' or GOOGLE_ACCESS_TOKEN")
        match ← liftIO (Import.fetchGoogleDocText id token) with
        | .error e => fail (.unprocessable s!"google doc fetch failed: {e}")
        | .ok t => pure t
  let inputs := Import.linesToIssues text
  let ids ← ctx.dbM (fun db => inputs.mapM (fun i => do pure (← Db.createIssue db i).id))
  created (Json.mkObj [("imported", ids.size), ("issueIds", toJson ids)])

/-! ## Comments -/

/-- The comments on an issue. Only for a visible issue, as with its history. -/
def listCommentsH (ctx : AppContext) (issueId : Int64) (actor : Option Actor) : ApiM ApiResponse := do
  match ← ctx.readM (readIfVisible · ⟨issueId⟩ actor (Db.issueComments · ⟨issueId⟩)) with
  | some comments => ok (toJson comments)
  | none => fail (.notFound s!"issue {issueId} not found")

def createCommentH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  ensureIssueVisible ctx ⟨issueId⟩ req.actor
  let input ← parseBody CommentInput req.body
  -- An approving review needs no explanation ("LGTM" is implied by the approval itself); every
  -- other comment, including a request-changes review, must say something.
  if input.body.trimAscii.isEmpty && input.review != some .approve then
    fail (.badRequest "comment body must not be empty")
  let authorId := req.actor.map (·.id)
  match ← ctx.dbM (fun db => do
      match ← Db.getIssue db ⟨issueId⟩ with
      | none => pure none
      | some _ => some <$> Db.createComment db ⟨issueId⟩ authorId input) with
  | some c => created (toJson c)
  | none => fail (.notFound s!"issue {issueId} not found")

/-- Whether `actor` may edit or delete comment `c` (its author, or an admin). -/
private def mayModifyComment (actor : Option Actor) (c : Comment) : Bool :=
  let isAuthor := actor.isSome && (actor.map (·.id.val)) == (c.authorId.map (·.val))
  let isAdmin := actor.map (·.admin) |>.getD false
  isAuthor || isAdmin

def updateCommentH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (fun db => do pure ((← Db.getComment db ⟨id⟩).map (·.issueId)))
    req.actor s!"comment {id}"
  match ← ctx.dbM (Db.getComment · ⟨id⟩) with
  | none => fail (.notFound s!"comment {id} not found")
  | some c =>
    unless mayModifyComment req.actor c do
      fail (.forbidden "only the comment's author or an admin may edit it")
    let input ← parseBody CommentInput req.body
    if input.body.trimAscii.isEmpty && c.review != some .approve then
      fail (.badRequest "comment body must not be empty")
    let actorId := req.actor.map (·.id)
    match ← ctx.dbM (fun db => do
        let updated ← Db.updateComment db ⟨id⟩ input.body
        if updated.isSome && input.body != c.body then
          Db.recordEvent db c.issueId actorId "comment_edited"
            (Json.mkObj [("commentId", toJson c.id), ("from", c.body), ("to", input.body)])
        pure updated) with
    | some updated => ok (toJson updated)
    | none => fail (.notFound s!"comment {id} not found")

def deleteCommentH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  ensureAttachedVisible ctx (fun db => do pure ((← Db.getComment db ⟨id⟩).map (·.issueId)))
    req.actor s!"comment {id}"
  match ← ctx.dbM (Db.getComment · ⟨id⟩) with
  | none => fail (.notFound s!"comment {id} not found")
  | some c =>
    unless mayModifyComment req.actor c do
      fail (.forbidden "only the comment's author or an admin may delete it")
    let actorId := req.actor.map (·.id)
    match ← ctx.dbM (fun db => do
        let removed ← Db.deleteComment db ⟨id⟩
        if removed then
          Db.recordEvent db c.issueId actorId "comment_deleted"
            (Json.mkObj [("commentId", toJson c.id)])
        pure removed) with
    | true => ok (Json.mkObj [("deleted", true)])
    | false => fail (.notFound s!"comment {id} not found")

/-! ## Participants and notifications -/

def subscribeH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    ensureIssueVisible ctx ⟨issueId⟩ req.actor
    match ← ctx.dbM (Db.getIssue · ⟨issueId⟩) with
    | none => fail (.notFound s!"issue {issueId} not found")
    | some _ =>
      ctx.dbM (fun db => Db.addParticipant db ⟨issueId⟩ a.id)
      ok (Json.mkObj [("participating", Json.bool true)])

def unsubscribeH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    ensureIssueVisible ctx ⟨issueId⟩ req.actor
    ctx.dbM (fun db => Db.removeParticipant db ⟨issueId⟩ a.id)
    ok (Json.mkObj [("participating", Json.bool false)])

/-- The default and largest page of `GET /me/notifications`. -/
def notificationMaxLimit : Nat := 500

def listNotificationsH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    let boolParam (name : String) : Option Bool :=
      (req.query name).bind (fun s => if s == "true" then some true else if s == "false" then some false else none)
    let readFilter := boolParam "read"
    let kind := req.query "kind"
    let doneFilter := boolParam "done"
    let parentId := (req.query "parent").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : IssueId))
    let labelId := (req.query "label").bind (·.toInt?) |>.map (fun n => (⟨Int64.ofInt n⟩ : LabelId))
    let q := req.query "q"
    let sortAsc := req.query "sort" == some "created_asc"
    let limit := min notificationMaxLimit
      ((req.query "limit").bind (·.toNat?) |>.getD notificationMaxLimit)
    let offset := (req.query "offset").bind (·.toNat?) |>.getD 0
    let rows ← ctx.readM (fun db =>
      Db.listNotifications db a.id (some a.groups) readFilter kind doneFilter parentId labelId q
        sortAsc (some limit) offset)
    pure (withNextOffset (← ok (toJson rows)) rows.size offset limit)

def unreadNotificationCountH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a => ok (Json.mkObj [("count", toJson (← ctx.readM (Db.unreadNotificationCount · a.id (some a.groups))))])

def markNotificationReadH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    if ← ctx.dbM (fun db => Db.markNotificationRead db ⟨id⟩ a.id (some a.groups)) then
      ok (Json.mkObj [("read", Json.bool true)])
    else fail (.notFound s!"notification {id} not found")

def markAllNotificationsReadH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    ctx.dbM (fun db => Db.markAllNotificationsRead db a.id)
    ok (Json.mkObj [("ok", Json.bool true)])

def markNotificationDoneH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    if ← ctx.dbM (fun db => Db.markNotificationDone db ⟨id⟩ a.id (some a.groups)) then
      ok (Json.mkObj [("done", Json.bool true)])
    else fail (.notFound s!"notification {id} not found")

/-! ## Review requests -/

private structure ReviewRequestReq where
  actorId : ActorId

private instance : FromJson ReviewRequestReq where
  fromJson? j := do pure { actorId := ← jsonField? j "actorId" }

-- Explicit, standalone "please review this" ask — independent of assignment (issue #5).
def requestReviewH (ctx : AppContext) (issueId : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some requester =>
    ensureIssueVisible ctx ⟨issueId⟩ req.actor
    let body ← parseBody ReviewRequestReq req.body
    match ← ctx.dbM (Db.getIssue · ⟨issueId⟩) with
    | none => fail (.notFound s!"issue {issueId} not found")
    | some _ =>
      match ← ctx.dbM (Db.getActor · body.actorId) with
      | none => fail (.unprocessable s!"actor {body.actorId.val} not found")
      | some _ =>
        let rr ← ctx.dbM (fun db => Db.requestReview db ⟨issueId⟩ body.actorId (some requester.id))
        created (toJson rr)

def cancelReviewRequestH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some actor =>
    -- Before the permission check, whose 403 would otherwise confirm the request exists.
    ensureAttachedVisible ctx (fun db => do pure ((← Db.getReviewRequest db ⟨id⟩).map (·.issueId)))
      req.actor s!"review request {id}"
    match ← ctx.dbM (Db.getReviewRequest · ⟨id⟩) with
    | none => fail (.notFound s!"review request {id} not found")
    | some rr =>
      -- The requested reviewer, whoever asked, or an admin may withdraw it.
      let allowed := actor.admin || actor.id.val == rr.actorId.val
        || (rr.requestedBy.map (·.val)) == some actor.id.val
      unless allowed do fail (.forbidden "only the requester, the requested reviewer, or an admin may withdraw this")
      if ← ctx.dbM (Db.cancelReviewRequest · ⟨id⟩) then
        ok (Json.mkObj [("deleted", true)])
      else fail (.notFound s!"review request {id} not found")

/-! ## API tokens -/

def listTokensH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a => ok (toJson (← ctx.readM (Db.listTokens · a.id)))

def createTokenH (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    let input ← parseBody TokenInput req.body
    -- Generate a high-entropy secret; store only its SHA-256 hash. The plaintext is returned
    -- exactly once, here, and cannot be recovered afterwards.
    let secret := "issues_pat_" ++ (← liftIO randomToken)
    let hash := Crypto.sha256Hex secret
    let pfx := String.ofList (secret.toList.take 15)
    let tok ← ctx.dbM (Db.createToken · a.id input.name hash pfx)
    created (toJson ({ token := tok, secret } : ApiTokenCreated))

def deleteTokenH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  match req.actor with
  | none => fail (.unauthorized "authentication required")
  | some a =>
    if ← ctx.dbM (Db.deleteToken · ⟨id⟩ a.id) then
      ok (Json.mkObj [("deleted", true)])
    else fail (.notFound s!"token {id} not found")

/-- Admin-only: list the API tokens belonging to another actor. -/
def listActorTokensH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  unless (req.actor.map (·.admin) |>.getD false) do fail (.forbidden "admin privileges required")
  match ← ctx.readM (Db.getActor · ⟨id⟩) with
  | none => fail (.notFound s!"actor {id} not found")
  | some a => ok (toJson (← ctx.readM (Db.listTokens · a.id)))

/-- Admin-only: mint an API token on behalf of another actor (e.g. a bot). The secret is returned
    exactly once, here. -/
def createActorTokenH (ctx : AppContext) (id : Int64) (req : Req) : ApiM ApiResponse := do
  unless (req.actor.map (·.admin) |>.getD false) do fail (.forbidden "admin privileges required")
  match ← ctx.dbM (Db.getActor · ⟨id⟩) with
  | none => fail (.notFound s!"actor {id} not found")
  | some a =>
    let input ← parseBody TokenInput req.body
    let secret := "issues_pat_" ++ (← liftIO randomToken)
    let hash := Crypto.sha256Hex secret
    let pfx := String.ofList (secret.toList.take 15)
    let tok ← ctx.dbM (Db.createToken · a.id input.name hash pfx)
    created (toJson ({ token := tok, secret } : ApiTokenCreated))

/-! ## File stores -/

/-- The configured file stores, by name — what the frontend needs to offer an upload target.
    Deliberately nothing else: endpoints and credentials stay on the server. -/
def listFileStoresH : ApiM ApiResponse := do
  let stores ← liftIO Plugins.allFileStores
  ok (toJson (stores.map fun s => Json.mkObj [("name", s.name), ("kind", s.kind)]))

/-- Mint a presigned upload URL in store `name`. The server chooses the object key — the minting
    actor's id, a random token, and the sanitised filename, under `uploads/` — so an upload can
    never overwrite an existing object and every object in the bucket names who minted its URL,
    even if no artifact is ever attached. The mint is also logged, and the key recorded
    (`Db.recordFileUpload`): a `file` artifact may only name a key minted here. An optional
    `issue` in the body binds the key to that issue straight away; without one it is bound to the
    first issue its minter attaches it to. The response carries everything the client needs: the
    URL to `PUT` the bytes to, the headers that must accompany them, and the key to write into the
    `file` artifact after. -/
def createUploadUrlH (ctx : AppContext) (name : String) (req : Req) : ApiM ApiResponse := do
  let some store ← liftIO (Plugins.fileStore? name)
    | fail (.notFound s!"no file store named '{name}' is configured")
  let body ← parseJsonBody req.body
  let issueId : Option IssueId := (body.getObjValAs? Int64 "issue").toOption.map (⟨·⟩)
  if let some i := issueId then ensureIssueVisible ctx i req.actor
  let filename := (body.getObjValAs? String "filename").toOption.getD ""
  if filename.isEmpty then fail (.badRequest "missing required field 'filename'")
  let contentType := (body.getObjValAs? String "contentType").toOption.getD "application/octet-stream"
  -- The content type is signed into the URL as a header. `Sigv4` canonicalises whitespace, but a
  -- control character has no business in a header value at all — refuse it rather than sign it.
  if contentType.toList.any (fun c => c.toNat < 0x20 || c.toNat == 0x7f) then
    fail (.badRequest "'contentType' must not contain control characters")
  let token ← liftIO randomToken
  let actorTag := match req.actor with
    | some a => s!"a{a.id.val}"
    | none => "anon"
  let key := s!"uploads/{actorTag}-{String.ofList (token.toList.take 16)}/{Plugins.sanitizeFilename filename}"
  match ← liftIO (store.uploadUrl key contentType) with
  | .error e => fail (.server s!"could not mint an upload URL: {e}")
  | .ok (url, headers) =>
    ctx.dbM (Db.recordFileUpload · store.name key (req.actor.map (·.id)) issueId)
    liftIO <| IO.eprintln s!"[taxis] upload url minted by {actorTag} in store '{store.name}': {key}"
    ok (Json.mkObj [
      ("url", url), ("key", key), ("store", store.name),
      ("headers", Json.mkObj (headers.toList.map fun (k, v) => (k, Json.str v)))])

/-! ## Plugins -/

def pluginsH : ApiM ApiResponse := do
  let arts ← liftIO Plugins.allArtifactHandlers
  let checks ← liftIO Plugins.allCheckHandlers
  let artJson := arts.map fun h => Json.mkObj [("kind", h.kind), ("fields", toJson h.fields)]
  let checkJson := checks.map fun h => Json.mkObj [("kind", h.kind), ("fields", toJson h.fields)]
  let depsKinds ← liftIO Plugins.repoDepsKinds
  ok (Json.mkObj [("artifactKinds", Json.arr artJson), ("checkKinds", Json.arr checkJson),
    ("repoDepsKinds", toJson depsKinds)])

/-! ## MCP

Serves the [Model Context Protocol](https://modelcontextprotocol.io) (JSON-RPC 2.0) at
`POST /mcp` — the tool set that used to be a standalone Python server
(`taxis-plugin/mcp/taxis_mcp.py`) proxying over HTTP back to this same API, now served in-process
by calling the resource handlers above directly instead of looping back out over HTTP. Session-
less: each POST carries one JSON-RPC request/response, authenticated the same way as any other API
call (`Authorization: Bearer <token>`, resolved by `resolveActor` before `dispatch` ever sees it)
— no MCP-level session id and no server-to-client SSE stream (no tool here is long-running or
needs a server-initiated notification), which the Streamable HTTP transport spec allows a
stateless, `POST`-only server to skip. -/

/-- Build a synthetic `Req` for an internal-only call into one of the handlers above, reusing the
    MCP request's already-resolved actor. -/
private def mcpSubReq (req : Req) (query : String → Option String := fun _ => none) (body : String := "") : Req :=
  { method := .get, segments := [], query, body, actor := req.actor }

/-- Read a tool argument as a query-string-shaped lookup (JSON scalars stringified, `null`/missing/
    non-scalar values absent) — covers every filter `taxis_list_issues` takes. -/
private def mcpArgsAsQuery (args : Json) : String → Option String := fun k =>
  match args.getObjVal? k with
  | .error _ => none
  | .ok (.str s) => some s
  | .ok (.num n) => some (toString n)
  | .ok (.bool b) => some (toString b)
  | .ok _ => none

private def mcpArgId (args : Json) : Option Int64 :=
  (args.getObjValAs? Int64 "id").toOption

/-- Tools that mutate data — gated the same way `dispatch`'s blanket mutating-method check gates
    REST writes, since `/mcp` is exempt from that check (one `POST` endpoint multiplexes both
    reads and writes, so "POST ⇒ needs auth" doesn't fit it — see `isAuthRoute`). -/
private def mcpToolNeedsAuth : String → Bool
  | "taxis_create_issue" | "taxis_update_issue" | "taxis_delete_issue" | "taxis_add_comment" => true
  | _ => false

/-- Run a resource handler for a tool call, converting its `ApiM` outcome into MCP's
    `(text, isError)` shape instead of letting a handler's `fail` abort the whole JSON-RPC
    response — a tool error is reported *inside* a successful `tools/call` result, not as an
    HTTP-level failure. -/
private def mcpRunTool (h : ApiM ApiResponse) : ApiM (String × Bool) := do
  match ← liftIO h.run with
  | .ok resp => pure (resp.body.pretty, false)
  | .error e => pure (e.message, true)

/-- How many issues `taxis_list_issues` returns when the call names no `limit`. -/
def mcpListIssuesLimit : Nat := 100

/-- Dispatch one `tools/call` to the same handler the equivalent REST endpoint uses. -/
def mcpCallTool (ctx : AppContext) (req : Req) (name : String) (args : Json) : ApiM (String × Bool) := do
  if mcpToolNeedsAuth name && req.actor.isNone then
    return ("authentication required", true)
  match name with
  | "taxis_list_issues" =>
    -- A smaller default page than the REST route's: the answer goes into a model's context.
    let query := mcpArgsAsQuery args
    let query := fun k => if k == "limit" then (query k).orElse (fun _ => some (toString mcpListIssuesLimit)) else query k
    mcpRunTool (listIssuesH ctx (mcpSubReq req (query := query)))
  | "taxis_get_issue" =>
    match mcpArgId args with
    | some id => mcpRunTool (getIssueH ctx id req.actor)
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_create_issue" => mcpRunTool (createIssueH ctx (mcpSubReq req (body := args.compress)))
  | "taxis_update_issue" =>
    match mcpArgId args with
    | some id => mcpRunTool (updateIssueH ctx id (mcpSubReq req (body := args.compress)))
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_delete_issue" =>
    match mcpArgId args with
    | some id => mcpRunTool (deleteIssueH ctx id req.actor)
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_add_comment" =>
    match mcpArgId args with
    | some id => mcpRunTool (createCommentH ctx id (mcpSubReq req (body := args.compress)))
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_list_comments" =>
    match mcpArgId args with
    | some id => mcpRunTool (listCommentsH ctx id req.actor)
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_issue_events" =>
    match mcpArgId args with
    | some id => mcpRunTool (listEventsH ctx id req.actor)
    | none => pure ("missing or invalid 'id'", true)
  | "taxis_list_labels" => mcpRunTool (listLabelsH ctx)
  | "taxis_list_actors" => mcpRunTool (listActorsH ctx req.actor)
  | "taxis_whoami" => mcpRunTool (meH (mcpSubReq req))
  | _ => pure (s!"unknown tool: {name}", true)

private def mcpRpcResult (id : Json) (result : Json) : ApiM ApiResponse :=
  ok (Json.mkObj [("jsonrpc", "2.0"), ("id", id), ("result", result)])

private def mcpRpcError (id : Json) (code : Int) (message : String) : ApiM ApiResponse :=
  ok (Json.mkObj [("jsonrpc", "2.0"), ("id", id),
    ("error", Json.mkObj [("code", Json.num code), ("message", Json.str message)])])

/-- `POST /mcp`: one JSON-RPC 2.0 request per call (batching was dropped in MCP's 2025-06-18
    revision, so this doesn't accept arrays). No `GET /mcp` / SSE stream — every tool here
    completes within one request/response, so there's nothing to stream. -/
def mcpHandler (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  match Json.parse req.body with
  | .error e => fail (.badRequest s!"invalid JSON-RPC request: {e}")
  | .ok msg =>
    let id : Json := msg.getObjVal? "id" |>.toOption.getD Json.null
    match (msg.getObjValAs? String "method").toOption with
    | none => fail (.badRequest "missing 'method'")
    | some "notifications/initialized" => pure { status := .accepted, body := Json.mkObj [] }
    | some "initialize" =>
      mcpRpcResult id (Json.mkObj [
        ("protocolVersion", Json.str mcpProtocolVersion),
        ("capabilities", Json.mkObj [("tools", Json.mkObj [])]),
        ("serverInfo", Json.mkObj [("name", Json.str "taxis"), ("version", Json.str Taxis.version)])])
    | some "ping" => mcpRpcResult id (Json.mkObj [])
    | some "tools/list" => mcpRpcResult id (Json.mkObj [("tools", Json.arr mcpTools)])
    | some "tools/call" =>
      let params := msg.getObjVal? "params" |>.toOption.getD (Json.mkObj [])
      let name := (params.getObjValAs? String "name").toOption.getD ""
      let args := params.getObjVal? "arguments" |>.toOption.getD (Json.mkObj [])
      let (text, isError) ← mcpCallTool ctx req name args
      mcpRpcResult id (Json.mkObj (
        [("content", Json.arr #[Json.mkObj [("type", Json.str "text"), ("text", Json.str text)]])] ++
        (if isError then [("isError", Json.bool true)] else [])))
    | some m =>
      -- An unrecognised *notification* (no id) is silently ignored per JSON-RPC; only a request
      -- (carries an id) gets a "method not found" error back.
      if msg.getObjVal? "id" |>.toOption |>.isSome then
        mcpRpcError id (-32601) s!"method not found: {m}"
      else
        pure { status := .accepted, body := Json.mkObj [] }

/-! ## Routing table -/

/-- Whether the request is to an authentication route, or the MCP endpoint — neither is gated by
    the blanket mutating-method check below: auth routes obviously can't require auth to reach,
    and `/mcp` multiplexes reads and writes behind a single `POST`, so it enforces authentication
    itself, per tool (`mcpToolNeedsAuth`), rather than by HTTP method. -/
private def isAuthRoute : List String → Bool
  | "auth" :: _ => true
  | ["mcp"] => true
  | _ => false

/-- Whether the route manages admin-only resources (actors, groups, labels, import). -/
private def isAdminResource : List String → Bool
  | "actors" :: _ | "groups" :: _ | "labels" :: _ | "import" :: _ => true
  | _ => false

/-- The routes a private instance still answers without a session: the sign-in routes themselves,
    and the two endpoints the sign-in screen is drawn from — `/session` says which methods exist
    and `/health` says the server is up, and neither carries anything from the tracker.

    Stated as the exception rather than by listing what private mode covers, so that a read route
    added later is private by default instead of by someone remembering to come back here. That
    includes `/mcp`, which is deliberately *not* exempt: it is exempt from the mutating check
    below (one `POST` multiplexes reads and writes, so "POST ⇒ needs auth" does not fit it) but
    an anonymous MCP read is exactly what private mode exists to refuse. -/
private def isPublicRoute : List String → Bool
  | "auth" :: _ => true
  | ["session"] | ["health"] => true
  | _ => false

/-- Route a request to a handler based on method and decoded path segments. -/
def dispatch (ctx : AppContext) (req : Req) : ApiM ApiResponse := do
  let mutating := req.method == .post || req.method == .patch || req.method == .delete
  -- Private mode: the whole instance needs a session, reads included.
  if !isPublicRoute req.segments && !ctx.mayRead req.actor then
    -- The two answers are not interchangeable. `401` means signing in would help, and the frontend
    -- draws sign-in buttons; `403` means it would not, because this account is not in the group
    -- that has access — which needs an administrator, not another trip through Google.
    if req.actor.isNone then fail (.unauthorized "authentication required")
    else fail (.forbidden "your account does not have access to this instance")
  -- A change made with the session cookie must come from the tracker's own pages: the browser
  -- sends the cookie with a request another site's page makes, too. API tokens are unaffected.
  if mutating && req.bySession && crossOrigin ctx req then
    fail (.forbidden "cross-origin request refused: changes with a browser session must come from this tracker's own pages")
  -- Anyone may read; making changes requires an authenticated actor. Unauthenticated users are
  -- therefore read-only.
  if req.actor.isNone && !isAuthRoute req.segments && mutating then
    fail (.unauthorized "authentication required")
  -- Managing actors/groups/labels and running imports requires admin privileges.
  if mutating && isAdminResource req.segments && !(req.actor.map (·.admin) |>.getD false) then
    fail (.forbidden "admin privileges required")
  match req.method, req.segments with
  | .get, ["health"] => ok (Json.mkObj [("status", "ok"), ("version", Taxis.version), ("oidcProviders", oidcProvidersJson ctx.config), ("googleEnabled", Json.bool ctx.config.googleConfigured), ("githubEnabled", Json.bool ctx.config.githubConfigured), ("private", Json.bool ctx.config.privateMode)])
  | .get, ["openapi.json"] => ok OpenApi.spec
  | .get, ["plugins"] => pluginsH
  | .get, ["filestores"] => listFileStoresH
  | .post, ["filestores", name, "upload-url"] => createUploadUrlH ctx name req
  | .get, ["graph"] => graphH ctx req.actor
  | .get, ["repo-graph"] => repoGraphH ctx req
  | .post, ["repo-graph", "refresh"] => repoGraphRefreshH req

  | .get, ["me"] => meH req
  | .get, ["session"] => sessionH ctx req
  | .get, ["auth", "oidc", name, "login"] => oidcLoginH ctx req name
  | .get, ["auth", "oidc", name, "callback"] => oidcCallbackH ctx req name
  | .post, ["auth", "oidc", name, "link"] => oidcLinkH ctx req name
  -- `[auth.google]`'s routes, kept so its registered redirect URI goes on working.
  | .get, ["auth", "google", "login"] => oidcLoginH ctx req "google"
  | .get, ["auth", "google", "callback"] => oidcCallbackH ctx req "google"
  | .get, ["auth", "github", "login"] => githubLoginH ctx
  | .get, ["auth", "github", "callback"] => githubCallbackH ctx req
  | .post, ["auth", "logout"] => logoutH ctx req
  | .post, ["auth", "dev-login"] => devLoginH ctx req

  | .post, ["mcp"] => mcpHandler ctx req

  | .get, ["actors"] => listActorsH ctx req.actor
  | .post, ["actors"] => createActorH ctx req
  | .get, ["actors", id] => getActorH ctx (← Req.parseId id) req.actor
  | .patch, ["actors", id] => updateActorH ctx (← Req.parseId id) req
  | .delete, ["actors", id] => deleteActorH ctx (← Req.parseId id)

  | .get, ["groups"] => listGroupsH ctx
  | .post, ["groups"] => createGroupH ctx req
  | .get, ["groups", id] => getGroupH ctx (← Req.parseId id)
  | .patch, ["groups", id] => updateGroupH ctx (← Req.parseId id) req
  | .delete, ["groups", id] => deleteGroupH ctx (← Req.parseId id)

  | .get, ["labels"] => listLabelsH ctx
  | .post, ["labels"] => createLabelH ctx req
  | .get, ["labels", id] => getLabelH ctx (← Req.parseId id)
  | .patch, ["labels", id] => updateLabelH ctx (← Req.parseId id) req
  | .delete, ["labels", id] => deleteLabelH ctx (← Req.parseId id)

  | .get, ["issues"] => listIssuesH ctx req
  | .post, ["issues"] => createIssueH ctx req
  -- Must precede the `["issues", id]` route: that pattern also matches "index", "page" and
  -- "repos", and would then fail parsing them as an id rather than falling through to here.
  | .get, ["issues", "index"] => issueIndexH ctx req
  | .get, ["issues", "page"] => issuePageH ctx req
  | .get, ["issues", "repos"] => issueReposH ctx req
  | .get, ["issues", id] => getIssueH ctx (← Req.parseId id) req.actor
  | .get, ["issues", id, "ancestors"] => issueAncestorsH ctx (← Req.parseId id) req.actor
  | .patch, ["issues", id] => updateIssueH ctx (← Req.parseId id) req
  | .delete, ["issues", id] => deleteIssueH ctx (← Req.parseId id) req.actor
  | .get, ["issues", id, "events"] => listEventsH ctx (← Req.parseId id) req.actor

  | .post, ["issues", id, "artifacts"] => createArtifactH ctx (← Req.parseId id) req
  | .patch, ["artifacts", id] => updateArtifactH ctx (← Req.parseId id) req
  | .delete, ["artifacts", id] => deleteArtifactH ctx (← Req.parseId id) req

  | .get, ["issues", id, "checks"] => listChecksH ctx (← Req.parseId id) req.actor
  | .post, ["issues", id, "checks"] => createCheckH ctx (← Req.parseId id) req
  | .post, ["checks", id, "run"] => runCheckH ctx (← Req.parseId id) req.actor
  | .patch, ["checks", id] => updateCheckH ctx (← Req.parseId id) req
  | .delete, ["checks", id] => deleteCheckH ctx (← Req.parseId id) req

  | .get, ["issues", id, "comments"] => listCommentsH ctx (← Req.parseId id) req.actor
  | .post, ["issues", id, "comments"] => createCommentH ctx (← Req.parseId id) req
  | .patch, ["comments", id] => updateCommentH ctx (← Req.parseId id) req
  | .delete, ["comments", id] => deleteCommentH ctx (← Req.parseId id) req

  | .post, ["issues", id, "subscribe"] => subscribeH ctx (← Req.parseId id) req
  | .post, ["issues", id, "unsubscribe"] => unsubscribeH ctx (← Req.parseId id) req

  | .post, ["issues", id, "review-requests"] => requestReviewH ctx (← Req.parseId id) req
  | .delete, ["review-requests", id] => cancelReviewRequestH ctx (← Req.parseId id) req

  | .get, ["me", "notifications"] => listNotificationsH ctx req
  | .get, ["me", "notifications", "unread-count"] => unreadNotificationCountH ctx req
  | .post, ["me", "notifications", "read-all"] => markAllNotificationsReadH ctx req
  | .post, ["me", "notifications", id, "read"] => markNotificationReadH ctx (← Req.parseId id) req
  | .post, ["me", "notifications", id, "done"] => markNotificationDoneH ctx (← Req.parseId id) req

  | .get, ["me", "tokens"] => listTokensH ctx req
  | .post, ["me", "tokens"] => createTokenH ctx req
  | .delete, ["me", "tokens", id] => deleteTokenH ctx (← Req.parseId id) req

  | .get, ["me", "identities"] => listMyIdentitiesH ctx req
  | .delete, ["me", "identities"] => unlinkMyIdentityH ctx req
  | .get, ["actors", id, "identities"] => listIdentitiesH ctx (← Req.parseId id) req
  | .delete, ["actors", id, "identities"] => unlinkIdentityH ctx (← Req.parseId id) req

  | .get, ["actors", id, "tokens"] => listActorTokensH ctx (← Req.parseId id) req
  | .post, ["actors", id, "tokens"] => createActorTokenH ctx (← Req.parseId id) req

  | .post, ["import", "github"] => importGithubH ctx req
  | .post, ["import", "gdoc"] => importGdocH ctx req

  | _, _ => fail (.notFound s!"no route for {req.method} /{"/".intercalate req.segments}")

end Taxis.Server
