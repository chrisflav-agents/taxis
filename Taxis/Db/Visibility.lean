import Taxis.Db.Connection

/-!
# Issue visibility, inherited down the containment tree

An issue restricted to some groups (`issue_visibility`) is hidden from everyone outside them, and
so is everything filed under it: an issue is visible to a reader only if it *and every one of its
ancestors* is. Without that, a child of a restricted issue carries the restricted work's subject
in its own title, and the parent's existence leaks through every list the child appears in.

Every read path filters through the predicate here, so the rule is stated once:

* `visibilitySql` — for reads over many issues (lists, the page, the naming index, the graph,
  siblings, notifications). It excludes the *hidden set*: the issues restricted to groups the reader
  is not in, plus all their descendants, computed by one recursive subquery that SQLite evaluates
  once per statement. Its cost is the size of the restricted subtrees, not of the tracker — the
  common case, a handful of restricted issues, costs a handful of index lookups.
* `issueVisible` — for reads of one issue. It walks the issue's parent chain instead, so it costs
  the depth of the issue rather than the size of the hidden set.
-/

namespace Taxis.Db

/-- An `(id, id, …)` tuple for an `IN` clause, over ids that came out of the database (see
    `idTuple` in `Issues.lean` for why interpolating them is safe). -/
private def groupTuple (gs : Array GroupId) : String :=
  "(" ++ ", ".intercalate (gs.toList.map (toString ·.val)) ++ ")"

/-- Whether the issue `idExpr` names passes its *own* visibility rows, ignoring its ancestors:
    unrestricted, or restricted to a group the reader is in. Only correct on its own where the
    ancestors are already known to be visible — the children of a visible issue, say. -/
def ownVisibilitySql (actorGroups : Option (Array GroupId)) (idExpr : String := "i.id") : String :=
  let unrestricted := s!"NOT EXISTS (SELECT 1 FROM issue_visibility v WHERE v.issue_id = {idExpr})"
  match actorGroups with
  | some gs =>
    if gs.isEmpty then unrestricted
    else
      s!"({unrestricted} OR EXISTS (SELECT 1 FROM issue_visibility v WHERE v.issue_id = {idExpr} AND v.group_id IN {groupTuple gs}))"
  | none => unrestricted

/-- A `SELECT` of the ids a reader with `actorGroups` may not see: every issue restricted to groups
    none of which is theirs, and every descendant of one.

    `UNION` rather than `UNION ALL`, so a parent cycle — which `setParent` refuses to create, but a
    recursive query must not hang on — ends the recursion instead of repeating it. -/
def hiddenIssuesSql (actorGroups : Option (Array GroupId)) : String :=
  let restricted := match actorGroups with
    | some gs =>
      if gs.isEmpty then "SELECT issue_id FROM issue_visibility"
      else
        "SELECT issue_id FROM issue_visibility GROUP BY issue_id HAVING MAX(group_id IN "
          ++ groupTuple gs ++ ") = 0"
    | none => "SELECT issue_id FROM issue_visibility"
  "WITH RECURSIVE hidden(id) AS (" ++ restricted ++ "
     UNION SELECT c.id FROM issues c JOIN hidden h ON c.parent_id = h.id)
   SELECT id FROM hidden"

/-- The SQL predicate restricting a read to the issues the reader may see, inheritance included.
    `idExpr` is the column holding the issue id — `i.id` over `issues i`, or a foreign key such as
    a notification's `n.issue_id`.

    Expressed as "not in the hidden set" rather than as "in the visible set": the visible set is
    most of the tracker, and naming it would put a query proportional to the whole table back into
    every page. -/
def visibilitySql (actorGroups : Option (Array GroupId)) (idExpr : String := "i.id") : String :=
  s!"{idExpr} NOT IN (" ++ hiddenIssuesSql actorGroups ++ ")"

private structure VisibleRow where
  visible : Bool
deriving SQLite.Row, Inhabited

/-- Whether issue `id` exists and a reader with `actorGroups` may see it: it and every ancestor
    pass their own visibility rows. One statement, walking up the parent chain. -/
def issueVisible (db : Conn) (id : IssueId) (actorGroups : Option (Array GroupId)) : IO Bool := do
  let stmt ← SQLite.prepare db (
    "WITH RECURSIVE chain(id, parent_id) AS (
       SELECT id, parent_id FROM issues WHERE id = ?1
       UNION
       SELECT i.id, i.parent_id FROM issues i JOIN chain c ON i.id = c.parent_id)
     SELECT EXISTS (SELECT 1 FROM issues WHERE id = ?1)
        AND NOT EXISTS (SELECT 1 FROM chain i WHERE NOT (" ++ ownVisibilitySql actorGroups ++ "))")
  SQLite.NullableQueryParam.bind stmt 1 (some id.val)
  let rows ← (stmt.resultsAs VisibleRow).toArray
  pure ((rows[0]?.map (·.visible)).getD false)

end Taxis.Db
