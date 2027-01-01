import Taxis
import Tests.Hardening
import Tests.AddressGuard

/-!
# Test suite

A self-contained test executable exercising JSON round-trips, the database layer (against a
temporary SQLite file), the plugin registry, and the visibility filter. Exits non-zero if any
check fails, so it works as `lake test` and in CI.
-/

open Lean Taxis Taxis.Db Taxis.Server

private def roundtrips [ToJson α] [FromJson α] [BEq α] (x : α) : Bool :=
  match (fromJson? (toJson x) : Except String α) with
  | .ok y => x == y
  | .error _ => false

private def okIs [BEq α] (e : Except String α) (x : α) : Bool :=
  match e with
  | .ok y => y == x
  | .error _ => false

/-! ## Command-line client

Pure checks, kept out of `main`'s `do` block: they need no IO, and a long run of `match`es inside
that block makes it slow to elaborate. -/

private def parseChecks : List (String × Bool) :=
  let opts : Array Cli.Opt := #[
    { name := "title", short := some 't', metavar := some "TEXT", help := "" },
    { name := "label", metavar := some "NAME", help := "", repeatable := true },
    { name := "json", help := "" }]
  let parsedOk (args : List String) (k : Cli.Parsed → Bool) : Bool :=
    match Cli.parseArgs opts args with | .ok p => k p | .error _ => false
  let invokes (args : List String) (path : List String) (k : Cli.Parsed → Bool := fun _ => true) :
      Bool :=
    match Cli.parseInvocation args with
    | .run c p => c.path == path && k p
    | _ => false
  [ ("positional and options interleave",
      parsedOk ["5", "--title", "x y", "--json", "6"] fun p =>
        p.positional == #["5", "6"] && p.get? "title" == some "x y" && p.has "json"),
    ("--name=value", parsedOk ["--title=a=b"] (·.get? "title" == some "a=b")),
    ("short option", parsedOk ["-t", "hi"] (·.get? "title" == some "hi")),
    ("repeatable collects in order",
      parsedOk ["--label", "a", "--label", "b"] (·.getAll "label" == #["a", "b"])),
    ("-- ends options", parsedOk ["--", "--title"] (·.positional == #["--title"])),
    ("unknown option refused", (Cli.parseArgs opts ["--titel", "x"]).toOption.isNone),
    ("missing value refused", (Cli.parseArgs opts ["--title"]).toOption.isNone),
    ("switch takes no value", (Cli.parseArgs opts ["--json=1"]).toOption.isNone),
    ("issue list with filters",
      invokes ["issue", "list", "--status", "open", "--json"] ["issue", "list"]
        fun p => p.get? "status" == some "open" && p.has "json"),
    ("global options before the command",
      invokes ["--json", "--url", "http://x", "issue", "show", "5"] ["issue", "show"]
        fun p => p.has "json" && p.get? "url" == some "http://x" && p.positional == #["5"]),
    ("two-word command", invokes ["issue", "attach-pr", "3", "--repo", "a/b"] ["issue", "attach-pr"]),
    ("one-word command", invokes ["whoami"] ["whoami"]),
    ("group list", invokes ["group", "list", "--json"] ["group", "list"] fun p => p.has "json"),
    ("create: --visibility is repeatable",
      invokes ["issue", "create", "-t", "x", "--visibility", "staff", "--visibility=4"] ["issue", "create"]
        fun p => p.getAll "visibility" == #["staff", "4"]),
    ("edit: --add-visibility and --remove-visibility",
      invokes ["issue", "edit", "3", "--add-visibility", "a", "--remove-visibility", "b", "--add-visibility", "c"]
        ["issue", "edit"]
        fun p => p.getAll "add-visibility" == #["a", "c"] && p.getAll "remove-visibility" == #["b"]),
    ("unknown verb is a usage error",
      match Cli.parseInvocation ["issue", "frobnicate"] with | .usage .. => true | _ => false),
    ("unknown option is a usage error",
      match Cli.parseInvocation ["issue", "list", "--bogus"] with | .usage .. => true | _ => false),
    ("--help shows the command's help",
      match Cli.parseInvocation ["issue", "claim", "--help"] with
      | .help t => t.startsWith "Usage: taxis issue claim" | _ => false),
    ("bare noun lists its commands",
      match Cli.parseInvocation ["context"] with
      | .help t => (t.splitOn "context add").length > 1 | _ => false),
    ("every command documents its endpoints (but config)",
      Cli.commands.all fun c => !c.endpoints.isEmpty || c.path == ["config"]),
    ("no arguments runs the server", !Cli.isClientInvocation []),
    ("server flags run the server", !Cli.isClientInvocation ["--config", "x.toml", "-v"]),
    ("a client command runs the client", Cli.isClientInvocation ["issue", "list"]),
    ("global flag then command runs the client", Cli.isClientInvocation ["--json", "label", "list"]),
    ("--help alone is the client's help", Cli.isClientInvocation ["--help"]) ]

private def configChecks : List (String × Bool) :=
  let fileCfg := Json.mkObj [("url", "https://taxis.example/"), ("token", "file-token")]
  let noEnv : String → Option String := fun _ => none
  let env (k : String) : Option String :=
    if k == "TAXIS_TOKEN" then some "env-token" else if k == "TAXIS_URL" then some "http://env" else none
  let resolves (r : Except String Cli.Settings) (k : Cli.Settings → Bool) : Bool :=
    match r with | .ok s => k s | .error _ => false
  [ ("config file url (trailing slash dropped) and token",
      resolves (Cli.resolveSettings (some fileCfg) none noEnv none none)
        fun s => s.url == "https://taxis.example" && s.token == some "file-token"),
    ("environment overrides the file",
      resolves (Cli.resolveSettings (some fileCfg) none env none none)
        fun s => s.url == "http://env" && s.token == some "env-token"),
    ("flags override everything",
      resolves (Cli.resolveSettings (some fileCfg) none env (some "http://flag") (some "placeholder"))
        fun s => s.url == "http://flag" && s.token == some "placeholder"),
    ("no url is an error", (Cli.resolveSettings none none noEnv none none).toOption.isNone),
    ("default config path under XDG_CONFIG_HOME",
      Cli.defaultConfigPath (fun k => if k == "XDG_CONFIG_HOME" then some "/x" else if k == "HOME" then some "/h" else none)
        == some "/x/taxis/config.toml"),
    ("default config path under HOME",
      Cli.defaultConfigPath (fun k => if k == "HOME" then some "/h" else none) == some "/h/.config/taxis/config.toml") ]

private def requestChecks : List (String × Bool) :=
  let cfgT : Client.Config := { url := "http://h", token := some "placeholder" }
  let cc := Http.curlConfig "PATCH" "http://h/api/issues/3" #[("Authorization", "Bearer tok")]
    (some "{\"title\":\"x\"}") (some "/etc/ca.pem")
  let has (s : String) := (cc.splitOn s).length == 2
  [ ("token sent as a bearer header, placeholder or not",
      (Client.apiHeaders cfgT).contains ("Authorization", "Bearer placeholder")),
    ("no token, no Authorization header",
      !(Client.apiHeaders { cfgT with token := none }).any (·.1 == "Authorization")),
    ("api url", Client.apiUrl cfgT "/issues/3" == "http://h/api/issues/3"),
    ("query encoding", Client.buildQuery #[("q", "a b&c"), ("state", "open")] == "?q=a%20b%26c&state=open"),
    ("curl quoting", Http.curlQuote "a\"b\\c\nd" == "\"a\\\"b\\\\c\\nd\""),
    ("curl config carries the method", has "request = \"PATCH\""),
    ("curl config carries the auth header", has "header = \"Authorization: Bearer tok\""),
    ("curl config carries the body as data-raw", has "data-raw = \"{\\\"title\\\":\\\"x\\\"}\""),
    ("curl config carries the CA bundle", has "cacert = \"/etc/ca.pem\""),
    ("curl config ends with the url", cc.endsWith "url = \"http://h/api/issues/3\"\n"),
    ("server error message extracted", Http.errorMessage "{\"error\":\"issue 9 not found\"}" == "issue 9 not found"),
    ("non-JSON error body kept", Http.errorMessage "Bad Gateway\n" == "Bad Gateway") ]

private def workChecks : List (String × Bool) :=
  let tgt : Cli.Work.RepoTarget := { repo := "acme/w", branch := "main" }
  let withMeta := Cli.Work.replaceTarget "Do it." (some (some tgt))
  let known : Array Label := #[{ id := ⟨10⟩, name := "o-claimed" }, { id := ⟨11⟩, name := "bug" },
    { id := ⟨12⟩, name := "Ready" }]
  let alice : Actor := { id := ⟨1⟩, email := "alice@x", displayName := "Alice" }
  let bob : Actor := { id := ⟨2⟩, email := "bob@x", displayName := "Bob" }
  let cur : Issue := { id := ⟨7⟩, title := "t", description := withMeta, labels := #[⟨10⟩, ⟨11⟩],
                       createdAt := ⟨0⟩, updatedAt := ⟨0⟩ }
  let editBody (r : Cli.Work.EditRequest) : Option String :=
    (Cli.Work.planEdit cur known #[] r).toOption.map (Client.issueUpdateBody · |>.compress)
  let mk (i : Int64) (p : Option Int64) : Issue :=
    { id := ⟨i⟩, title := "", parent := p.map (⟨·⟩), createdAt := ⟨0⟩, updatedAt := ⟨0⟩ }
  let createReq : Cli.Work.CreateRequest :=
    { title := "New", parent := some ⟨1⟩, target := some tgt, labels := ["bug"], assignees := ["Alice"] }
  let groups : Array Group := #[{ id := ⟨3⟩, name := "Staff" }, { id := ⟨4⟩, name := "agents" },
    { id := ⟨5⟩, name := "4" }]
  let restricted : Issue := { cur with visibility := #[⟨3⟩] }
  let visBody (r : Cli.Work.EditRequest) : Option String :=
    (Cli.Work.planEdit restricted known #[] r groups).toOption.map (Client.issueUpdateBody · |>.compress)
  [ ("target round-trips through the description", Cli.Work.targetOf withMeta == some tgt),
    ("human text strips the metadata", Cli.Work.humanText withMeta == "Do it."),
    ("replacing the text keeps the target",
      Cli.Work.targetOf (Cli.Work.replaceHuman withMeta "New text") == some tgt &&
      Cli.Work.humanText (Cli.Work.replaceHuman withMeta "New text") == "New text"),
    ("clearing the target", Cli.Work.replaceTarget withMeta (some none) == "Do it."),
    ("other metadata survives a target change",
      ((Cli.Work.decodeMeta (Cli.Work.replaceTarget (Cli.Work.encodeMeta "p" [("reviewer", Json.mkObj [])])
        (some (some tgt)))).2.getObjVal? "reviewer").toOption.isSome),
    ("parse repo", okIs (Cli.Work.parseRepo "a/b") "a/b" && (Cli.Work.parseRepo "ab").toOption.isNone),
    ("status: open + claim label is claimed", Cli.Work.statusOf .open #[⟨10⟩] (some ⟨10⟩) == .claimed),
    ("status: closed is abandoned", Cli.Work.statusOf .closed #[⟨10⟩] (some ⟨10⟩) == .abandoned),
    ("label add keeps the rest",
      okIs (Cli.Work.planLabels known #[⟨10⟩, ⟨11⟩] ["ready"] []) #[⟨10⟩, ⟨11⟩, ⟨12⟩]),
    ("label remove, case-insensitively", okIs (Cli.Work.planLabels known #[⟨10⟩, ⟨11⟩] [] ["BUG"]) #[⟨10⟩]),
    ("reserved labels refused", (Cli.Work.planLabels known #[] ["o-claimed"] []).toOption.isNone),
    ("unknown label refused", (Cli.Work.planLabels known #[] ["nope"] []).toOption.isNone),
    ("assignees by name or email",
      okIs (Cli.Work.planAssignees #[alice, bob] #[⟨1⟩] ["BOB"] ["alice@x"]) #[⟨2⟩]),
    ("edit: a label add writes only labels, keeping the claim label",
      editBody { addLabels := ["ready"] } == some "{\"labels\":[10,11,12]}"),
    ("edit: completing drops the claim label and sets the state",
      editBody { status := some .completed } == some "{\"labels\":[11],\"state\":\"completed\"}"),
    ("edit: detach and clear dependencies",
      editBody { parent := some none, dependencies := some #[] } == some "{\"dependencies\":[],\"parent\":null}"),
    ("edit: a new description keeps the target metadata",
      match Cli.Work.planEdit cur known #[] { description := some "Rewritten" } with
      | .ok u => (u.description.map Cli.Work.targetOf) == some (some tgt) &&
                 (u.description.map Cli.Work.humanText) == some "Rewritten"
      | .error _ => false),
    ("edit: --status and --state together refused",
      (Cli.Work.planEdit cur known #[] { status := some .open, state := some .open }).toOption.isNone),
    ("create: labels, assignees, parent and target",
      match Cli.Work.planCreate known #[alice] createReq with
      | .ok i => i.labels == #[⟨11⟩] && i.assignees == #[⟨1⟩] && i.parent == some ⟨1⟩ &&
                 Cli.Work.targetOf i.description == some tgt
      | .error _ => false),
    ("group by name, case-insensitively", okIs ((Cli.Work.findGroup groups "staff").map (·.id)) ⟨3⟩),
    ("group by id, with or without #",
      okIs ((Cli.Work.findGroup groups "3").map (·.id)) ⟨3⟩ && okIs ((Cli.Work.findGroup groups "#4").map (·.id)) ⟨4⟩),
    ("a group name wins over an id", okIs ((Cli.Work.findGroup groups "4").map (·.id)) ⟨5⟩),
    ("unknown group refused, naming the known ones",
      match Cli.Work.findGroup groups "nope" with
      | .error e => (e.splitOn "no such group: nope").length == 2 && (e.splitOn "Staff (3)").length == 2
      | .ok _ => false),
    ("unknown group id refused", (Cli.Work.findGroup groups "99").toOption.isNone),
    ("group names for display", Cli.Work.groupNames groups #[⟨4⟩, ⟨9⟩] == #["agents", "#9"]),
    ("visibility add keeps the rest",
      okIs (Cli.Work.planVisibility groups #[⟨3⟩] ["agents", "3"] []) #[⟨3⟩, ⟨4⟩]),
    ("edit: a visibility add writes only visibility",
      visBody { addVisibility := ["agents"] } == some "{\"visibility\":[3,4]}"),
    ("edit: removing the last group makes the issue public",
      visBody { removeVisibility := ["Staff"] } == some "{\"visibility\":[]}"),
    ("edit: an unknown visibility group is refused",
      (Cli.Work.planEdit restricted known #[] { addVisibility := ["nope"] } groups).toOption.isNone),
    ("edit: without visibility options no visibility is sent",
      editBody { title := some "x" } == some "{\"title\":\"x\"}"),
    ("create: visibility groups by name or id",
      match Cli.Work.planCreate known #[] { title := "V", visibility := ["staff", "4"] } groups with
      | .ok i => i.visibility == #[⟨3⟩, ⟨5⟩]
      | .error _ => false),
    ("split: children from options",
      okIs (Cli.Work.childrenFromOptions #[("child", "A"), ("child-description", "da"), ("task", "x"), ("child", "B")])
        #[{ title := "A", description := "da" }, { title := "B" }]),
    ("split: a description before any child is refused",
      (Cli.Work.childrenFromOptions #[("child-description", "d")]).toOption.isNone),
    ("split: children from JSON",
      okIs (Cli.Work.childrenFromJson (Json.arr #[Json.mkObj [("title", "A"), ("target_repo", "o/r"), ("target_branch", "b")]]))
        #[{ title := "A", target := some { repo := "o/r", branch := "b" } }]),
    ("descendants of a project",
      (Cli.Work.descendantsOf #[mk 1 none, mk 2 (some 1), mk 3 (some 2), mk 4 none] ⟨1⟩).map (·.id.val) == #[2, 3]),
    ("claim payload",
      ((Cli.Work.sessionPayload "t1" "claude" "2026-01-01T00:00:00Z").getObjValAs? String "task_id").toOption == some "t1"),
    ("pr payload carries the url the handler requires",
      okIs ((Cli.Work.prPayload "a/b" 7 "feat").getObjValAs? String "url") "https://github.com/a/b/pull/7") ]

private def cliChecks : List (String × List (String × Bool)) :=
  [ ("CLI: argument parsing", parseChecks), ("CLI: configuration", configChecks),
    ("CLI: requests", requestChecks), ("CLI: work conventions", workChecks) ]

/-! ### Inherited visibility (taxis #483)

An issue is visible only if every ancestor is. Checked through `dispatch`, against a database of
its own, so what is asserted is what an API client actually gets back. -/

/-- The ids in a JSON array of objects carrying `id`. -/
private def jsonIds (j : Json) : Array Int :=
  match j with
  | .arr xs => xs.filterMap fun x => (x.getObjValAs? Int "id").toOption
  | _ => #[]

private def inheritedVisibilityChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-visibility-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let ctx ← AppContext.create { dbPath := path }
  let (staff, member, outsider, root, child, grandchild, pub, pubChild, pubSecret) ← ctx.withDb fun db => do
    let staff ← createGroup db { name := "staff" }
    let others ← createGroup db { name := "others" }
    let member ← createActor db { email := "m@x.io", displayName := "M", groups := #[staff.id] }
    let outsider ← createActor db { email := "o@x.io", displayName := "O", groups := #[others.id] }
    -- A restricted root with public descendants two levels down: the shape `taxis issue split`
    -- produces when nobody thinks to copy the visibility down.
    let root ← createIssue db { title := "secret root", visibility := #[staff.id] }
    let child ← createIssue db { title := "secret child", parent := some root.id }
    let grandchild ← createIssue db { title := "secret grandchild", parent := some child.id }
    -- A public tree, with one restricted leaf in it.
    let pub ← createIssue db { title := "open root" }
    let pubChild ← createIssue db { title := "open child", parent := some pub.id }
    let pubSecret ← createIssue db { title := "secret leaf", parent := some pub.id,
                                     visibility := #[staff.id] }
    let _ ← createComment db grandchild.id (some member.id) { body := "secret comment" }
    addParticipant db grandchild.id outsider.id
    fanOutNotification db grandchild.id none "comment"
    pure (staff, member, outsider, root, child, grandchild, pub, pubChild, pubSecret)
  let _ := staff
  let get (actor : Option Actor) (segments : List String) (query : List (String × String) := []) :
      IO (Option Json) := do
    let req : Req := { method := .get, segments, query := fun k => query.lookup k, body := "", actor }
    match ← (dispatch ctx req).run with
    | .ok r => pure (some r.body)
    | .error _ => pure none
  let issue (i : Issue) : List String := ["issues", toString i.id.val]
  let anyIds (j : Option Json) : Array Int := (j.map jsonIds).getD #[]
  let ids (is : List Issue) : Array Int := is.toArray.map (·.id.val.toInt)
  let sameSet (a b : Array Int) : Bool := a.size == b.size && a.all b.contains
  let m := some member
  let o := some outsider
  let mut out : List (String × Bool) := []
  -- Hidden parent hides child; hidden grandparent hides grandchild.
  out := out ++ [
    ("restricted root hidden from an outsider", (← get o (issue root)).isNone),
    ("child of a hidden parent is hidden", (← get o (issue child)).isNone),
    ("grandchild of a hidden grandparent is hidden", (← get o (issue grandchild)).isNone),
    ("…and from an anonymous reader", (← get none (issue grandchild)).isNone),
    ("hidden child's comments are hidden", (← get o (issue child ++ ["comments"])).isNone),
    ("hidden grandchild's comments are hidden", (← get o (issue grandchild ++ ["comments"])).isNone),
    ("hidden grandchild's checks are hidden", (← get o (issue grandchild ++ ["checks"])).isNone),
    ("hidden grandchild's history is hidden", (← get o (issue grandchild ++ ["events"])).isNone),
    ("hidden grandchild has no ancestor trail",
      anyIds (← get o (issue grandchild ++ ["ancestors"])) == #[]),
    ("outsider is not notified through a hidden issue",
      anyIds (← get o ["me", "notifications"]) == #[]),
    ("…and the unread count agrees",
      ((← get o ["me", "notifications", "unread-count"]).bind
        (·.getObjValAs? Nat "count" |>.toOption)) == some 0)]
  -- A visible chain stays visible.
  out := out ++ [
    ("member sees the restricted root", (← get m (issue root)).isSome),
    ("member sees its grandchild", (← get m (issue grandchild)).isSome),
    ("member sees the grandchild's comments",
      (anyIds (← get m (issue grandchild ++ ["comments"]))).size == 1),
    ("member's trail names the whole chain",
      anyIds (← get m (issue grandchild ++ ["ancestors"])) == ids [root, child]),
    ("a public chain stays visible to anyone", (← get none (issue pubChild)).isSome)]
  -- Every list agrees with the single-issue reads.
  let outsiderSees := ids [pub, pubChild]
  let memberSees := ids [root, child, grandchild, pub, pubChild, pubSecret]
  out := out ++ [
    ("issue list omits hidden descendants", sameSet (anyIds (← get o ["issues"])) outsiderSees),
    ("issue list shows a member the whole chain", sameSet (anyIds (← get m ["issues"])) memberSees),
    ("a search does not find a hidden descendant",
      anyIds (← get o ["issues"] [("q", "secret")]) == #[]),
    ("filtering by a hidden parent finds nothing",
      anyIds (← get o ["issues"] [("parent", toString child.id.val)]) == #[]),
    ("naming index omits hidden descendants",
      sameSet (anyIds (← get o ["issues", "index"])) outsiderSees),
    ("naming index cannot be asked for a hidden id",
      anyIds (← get o ["issues", "index"] [("ids", s!"{child.id.val},{grandchild.id.val}")]) == #[]),
    ("graph omits hidden descendants",
      sameSet ((← get o ["graph"]).bind (·.getObjVal? "nodes" |>.toOption) |>.map jsonIds |>.getD #[])
        outsiderSees)]
  -- `GET /issues?limit=` used to filter after limiting, so a page could come back short of rows
  -- that existed.
  let limited := anyIds (← get o ["issues"] [("limit", "2")])
  out := out ++ [("a limited list is filled with visible rows", sameSet limited outsiderSees)]
  -- The page: counts match the rows, and paging one row at a time walks exactly the visible set.
  let page ← get o ["issues", "page"]
  let total := page.bind (·.getObjValAs? Nat "total" |>.toOption)
  let openCount := page.bind (fun p => (p.getObjVal? "stateCounts").toOption) |>.bind
    (·.getObjValAs? Nat "open" |>.toOption)
  out := out ++ [
    ("page total counts only visible issues", total == some outsiderSees.size),
    ("page state counts agree with the total", openCount == some outsiderSees.size),
    ("page rows are the visible issues",
      sameSet (((page.bind (·.getObjVal? "issues" |>.toOption)).map jsonIds).getD #[]) outsiderSees)]
  let mut walked : Array Int := #[]
  let mut cursor : Option String := none
  for _ in [0:10] do
    let q := [("limit", "1")] ++ (cursor.map (fun c => [("cursor", c)])).getD []
    let p ← get o ["issues", "page"] q
    walked := walked ++ (((p.bind (·.getObjVal? "issues" |>.toOption)).map jsonIds).getD #[])
    cursor := p.bind (·.getObjValAs? String "nextCursor" |>.toOption)
    if cursor.isNone then break
  out := out ++ [("paging one row at a time walks exactly the visible set",
    walked.size == outsiderSees.size && sameSet walked outsiderSees)]
  -- A child count names only the children the reader may see, so the tree does not offer to unfold
  -- into nothing, nor count what it hides.
  let childCountOf (j : Option Json) (i : Issue) : Option Nat := do
    let rows ← (← j).getObjVal? "issues" |>.toOption
    let .arr rs := rows | none
    let r ← rs.find? (fun r => (r.getObjValAs? Int "id").toOption == some i.id.val.toInt)
    (r.getObjValAs? Nat "childCount").toOption
  out := out ++ [
    ("child count leaves out a hidden child", childCountOf page pub == some 1),
    ("member's child count includes it", childCountOf (← get m ["issues", "page"]) pub == some 2)]
  -- Siblings embedded in the detail view only count what the reader may see.
  let sibCount (j : Option Json) : Option Nat :=
    j.bind (·.getObjVal? "siblings" |>.toOption) |>.bind (·.getObjValAs? Nat "count" |>.toOption)
  out := out ++ [
    ("sibling count leaves out a hidden sibling", sibCount (← get o (issue pubChild)) == some 1),
    ("member's sibling count includes it", sibCount (← get m (issue pubChild)) == some 2)]
  -- Writes treat a hidden issue as absent too: most of them answer with what they changed.
  let send (actor : Option Actor) (method : Std.Http.Method) (segments : List String) (body : String) :
      IO Bool := do
    let req : Req := { method, segments, query := fun _ => none, body, actor }
    pure (match ← (dispatch ctx req).run with | .ok _ => true | .error _ => false)
  out := out ++ [
    ("an outsider cannot edit a hidden descendant",
      !(← send o .patch (issue grandchild) (Json.mkObj [("title", "x")]).compress)),
    ("an outsider cannot comment on a hidden descendant",
      !(← send o .post (issue grandchild ++ ["comments"]) (Json.mkObj [("body", "x")]).compress)),
    ("an outsider cannot file an issue under a hidden parent",
      !(← send o .post ["issues"] (Json.mkObj [("title", "x"), ("parent", toJson child.id)]).compress)),
    ("an outsider cannot move an issue under a hidden parent",
      !(← send o .patch (issue pubChild) (Json.mkObj [("parent", toJson child.id)]).compress)),
    ("an outsider cannot delete a hidden descendant", !(← send o .delete (issue grandchild) "")),
    ("the grandchild survived", (← get m (issue grandchild)).isSome),
    ("a member can edit it", ← send m .patch (issue grandchild) (Json.mkObj [("title", "secret gc")]).compress)]
  -- Everything hanging off a hidden descendant answers an outsider with the `404` a missing id
  -- gets, and is left as it was.
  let (art, chk, rr, note) ← ctx.withDb fun db => do
    let art ← createArtifact db grandchild.id
      { kind := "repository", payload := Json.mkObj [("url", "https://github.com/private/thing")] }
    let _ ← createArtifact db root.id
      { kind := "repository", payload := Json.mkObj [("url", "https://github.com/private/root")] }
    let chk ← createCheck db grandchild.id { kind := "dependencies-complete" }
    -- The outsider is the one asked to review: who may withdraw a request is checked after
    -- visibility, so a `403` cannot stand in for the `404`.
    let rr ← requestReview db grandchild.id outsider.id (some member.id)
    let notes ← listNotifications db outsider.id (some #[staff.id])
    pure (art, chk, rr, notes[0]!)
  let call (actor : Option Actor) (method : Std.Http.Method) (segments : List String)
      (body : String := "") (query : List (String × String) := []) : IO (Except ApiError Json) := do
    let req : Req := { method, segments, query := fun k => query.lookup k, body, actor }
    match ← (dispatch ctx req).run with
    | .ok r => pure (.ok r.body)
    | .error e => pure (.error e)
  let isNotFound (r : Except ApiError Json) : Bool := r matches .error (.notFound _)
  let artifactBody := (Json.mkObj [("kind", "repository"),
    ("payload", Json.mkObj [("url", "https://github.com/o/r")])]).compress
  out := out ++ [
    ("an outsider cannot attach an artifact to a hidden descendant",
      isNotFound (← call o .post (issue grandchild ++ ["artifacts"]) artifactBody)),
    ("an outsider cannot delete a hidden descendant's artifact",
      isNotFound (← call o .delete ["artifacts", toString art.id.val])),
    ("the artifact survived", (← ctx.withDb (getArtifact · art.id)).isSome),
    ("an outsider cannot run a hidden descendant's check",
      isNotFound (← call o .post ["checks", toString chk.id.val, "run"])),
    ("a member can run it", (← call m .post ["checks", toString chk.id.val, "run"]) matches .ok _),
    ("an outsider cannot withdraw a review request on a hidden descendant",
      isNotFound (← call o .delete ["review-requests", toString rr.id.val])),
    ("the review request survived", (← ctx.withDb (getReviewRequest · rr.id)).isSome),
    ("an outsider cannot unsubscribe from a hidden descendant",
      isNotFound (← call o .post (issue grandchild ++ ["unsubscribe"]))),
    ("…and so stays a participant", ← ctx.withDb (isParticipant · grandchild.id outsider.id)),
    ("an outsider cannot mark a hidden issue's notification read",
      isNotFound (← call o .post ["me", "notifications", toString note.id.val, "read"])),
    ("…nor done",
      isNotFound (← call o .post ["me", "notifications", toString note.id.val, "done"])),
    ("the notification is untouched",
      (← ctx.withDb (listNotifications · outsider.id (some #[staff.id]))).all
        (fun n => !n.read && !n.done))]
  -- A dependency on a hidden issue is refused exactly as one on a missing issue is; one the issue
  -- already has is kept when an edit sends the whole set back.
  let depsBody (ds : List IssueId) : String :=
    (Json.mkObj [("dependencies", toJson ds.toArray)]).compress
  let refusal (r : Except ApiError Json) : Option String :=
    match r with | .error (.unprocessable msg) => some msg | _ => none
  let missing : IssueId := ⟨999999⟩
  let onHidden ← call o .patch (issue pub) (depsBody [grandchild.id])
  let onMissing ← call o .patch (issue pub) (depsBody [missing])
  out := out ++ [
    ("an outsider cannot depend on a hidden issue",
      refusal onHidden == some s!"dependency issue {grandchild.id.val} not found"),
    ("…with the refusal a missing issue gets",
      refusal onMissing == some s!"dependency issue {missing.val} not found"),
    ("…nor file an issue depending on one",
      refusal (← call o .post ["issues"]
        (Json.mkObj [("title", "x"), ("dependencies", toJson #[grandchild.id])]).compress)
        == some s!"dependency issue {grandchild.id.val} not found"),
    ("the refused edit changed nothing",
      ((← ctx.withDb (getIssue · pub.id)).map (·.dependencies.size)) == some 0),
    ("a member can depend on it", (← call m .patch (issue pubChild) (depsBody [grandchild.id])) matches .ok _),
    ("an outsider's edit may send back a hidden dependency already there",
      (← call o .patch (issue pubChild) (depsBody [grandchild.id, pub.id])) matches .ok _),
    ("…which is kept", sameSet (((← ctx.withDb (getIssue · pubChild.id)).map
      (·.dependencies.map (·.val.toInt))).getD #[]) (ids [grandchild, pub]))]
  -- `/issues/repos` names what a member inherits and nothing for an outsider.
  let repos (actor : Option Actor) : IO (Option Json) := do
    match ← call actor .get ["issues", "repos"] (query := [("ids", s!"{child.id.val},{pub.id.val}")]) with
    | .ok j => pure (some j)
    | .error _ => pure none
  let repoOf (j : Option Json) (i : Issue) : Option String := do
    let .arr rs ← j | none
    let r ← rs.find? (fun r => (r.getObjValAs? Int "issue").toOption == some i.id.val.toInt)
    (r.getObjVal? "repo").toOption >>= (·.getObjValAs? String "name" |>.toOption)
  let memberRepos ← repos m
  let outsiderRepos ← repos o
  out := out ++ [
    ("a member's repository is inherited through a restricted ancestor",
      repoOf memberRepos child == some "root"),
    ("…and an issue without one answers null",
      repoOf memberRepos pub == none && (match memberRepos with | some (.arr rs) => rs.size == 2 | _ => false)),
    ("an outsider is told nothing about a hidden id",
      match outsiderRepos with | some (.arr rs) => rs.size == 1 && repoOf outsiderRepos child == none | _ => false)]
  -- A parent cycle written straight into the database, past `setParent`'s refusal: the queries that
  -- walk the tree must still end, and still hide everything in and under a restricted cycle.
  let cyc ← ctx.withDb fun db => do
    let a ← createIssue db { title := "cycle a", visibility := #[staff.id] }
    let b ← createIssue db { title := "cycle b", parent := some a.id }
    let c ← createIssue db { title := "under the cycle", parent := some b.id }
    db.exec s!"UPDATE issues SET parent_id = {b.id.val} WHERE id = {a.id.val}"
    let outsiderSees ← [a, b, c].mapM (issueVisible db ·.id (some outsider.groups))
    let memberSees ← [a, b, c].mapM (issueVisible db ·.id (some member.groups))
    let listed ← listIssues db (some outsider.groups) none none (some "cycle") none
    let trail ← issueAncestors db c.id (some member.groups)
    let trailOfVisible ← ancestorsOfVisible db c.id
    let moved ← try
        let _ ← updateIssue db b.id { parent := some (some c.id) }
        pure false
      catch _ => pure true
    pure (outsiderSees, memberSees, listed, trail, trailOfVisible, moved)
  let (outsiderSees, memberSees, listed, trail, trailOfVisible, moved) := cyc
  out := out ++ [
    ("a restricted parent cycle is hidden from an outsider", outsiderSees.all (! ·)),
    ("…along with what is filed under it", listed.isEmpty),
    ("a member sees the whole cycle", memberSees.all id),
    ("the ancestor trail of a cyclic chain ends", trail.size > 0 && trail.size ≤ 64),
    ("…and so does the unchecked one", trailOfVisible.size == trail.size),
    ("closing another cycle through it is still refused", moved)]
  pure out

/-- Who sees what of an actor record: `/actors`, `/actors/{id}`, an issue's `assignedActors` and the
    MCP `taxis_list_actors` tool, for an anonymous reader, a signed-in non-admin, the actor
    themself and an administrator — on a public instance and in private mode. -/
private def actorPrivacyChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-actor-privacy-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let ctx ← AppContext.create { dbPath := path }
  let (alice, bob, admin, issue) ← ctx.withDb fun db => do
    let staff ← createGroup db { name := "staff" }
    let alice ← createActor db { email := "alice@x.io", displayName := "Alice", groups := #[staff.id],
                                 githubId := some "gh-alice" }
    let bob ← createActor db { email := "bob@x.io", displayName := "Bob", githubId := some "gh-bob" }
    linkIdentity db alice.id "google" googleIssuer "g-alice" (some "alice@x.io")
    linkIdentity db bob.id "pyle" "https://pyle.example" "g-bob" none
    let admin ← createActor db { email := "root@x.io", displayName := "Root", admin := true }
    let issue ← createIssue db { title := "assigned", assignees := #[alice.id] }
    let _ ← createComment db issue.id (some alice.id) { body := "hello" }
    pure (alice, bob, admin, issue)
  let run (ctx : AppContext) (actor : Option Actor) (segments : List String)
      (method : Std.Http.Method := .get) (body := "") : IO (Except ApiError Json) := do
    let req : Req := { method, segments, query := fun _ => none, body, actor }
    match ← (dispatch ctx req).run with
    | .ok r => pure (.ok r.body)
    | .error e => pure (.error e)
  let text (r : Except ApiError Json) : String :=
    match r with | .ok j => j.compress | .error _ => ""
  let has (r : Except ApiError Json) (needle : String) : Bool :=
    ((text r).splitOn needle).length > 1
  let leaksNothing (r : Except ApiError Json) : Bool :=
    !(has r "@x.io") && !(has r "g-alice") && !(has r "gh-alice") && !(has r "g-bob")
      && !(has r "\"groups\"") && !(has r "\"admin\"")
  let actorsList := ["actors"]
  let aliceRoute := ["actors", toString alice.id.val]
  let issueRoute := ["issues", toString issue.id.val]
  let mcpBody := "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\
    \"params\":{\"name\":\"taxis_list_actors\",\"arguments\":{}}}"
  let mut out : List (String × Bool) := []
  -- Anonymous readers on a public instance: names, never emails, provider ids or groups.
  let anonList ← run ctx none actorsList
  let anonOne ← run ctx none aliceRoute
  let anonIssue ← run ctx none issueRoute
  let anonMcp ← run ctx none ["mcp"] .post mcpBody
  out := out ++ [
    ("anonymous /actors answers", anonList matches .ok _),
    ("anonymous /actors still names actors", has anonList "\"Alice\"" && has anonList "\"Bob\""),
    ("anonymous /actors has no emails, provider ids or groups", leaksNothing anonList),
    ("anonymous /actors/{id} has no email or provider ids",
      has anonOne "\"Alice\"" && leaksNothing anonOne),
    ("anonymous issue detail names the assignee", has anonIssue "\"Alice\""),
    ("anonymous issue detail contains no email or provider id", leaksNothing anonIssue),
    ("anonymous MCP taxis_list_actors has no emails",
      has anonMcp "Alice" && !(has anonMcp "@x.io") && !(has anonMcp "g-alice"))]
  -- A signed-in non-admin: emails yes, other actors' provider ids no, their own yes.
  let bobList ← run ctx (some bob) actorsList
  let bobOnAlice ← run ctx (some bob) aliceRoute
  let bobIssue ← run ctx (some bob) issueRoute
  let aliceSelf ← run ctx (some alice) aliceRoute
  let bobMcp ← run ctx (some bob) ["mcp"] .post mcpBody
  out := out ++ [
    ("non-admin sees emails", has bobList "alice@x.io" && has bobList "root@x.io"),
    ("non-admin sees no other actor's provider ids",
      !(has bobList "g-alice") && !(has bobList "gh-alice") && !(has bobOnAlice "g-alice")
        && !(has bobIssue "g-alice")),
    ("non-admin sees their own provider id", has bobList "gh-bob"),
    ("an actor sees their own provider ids", has aliceSelf "gh-alice"),
    ("an actor record carries no OpenID Connect subject, even one's own",
      !(has aliceSelf "g-alice") && !(has bobList "g-bob")),
    ("non-admin MCP taxis_list_actors has emails but no other provider ids",
      has bobMcp "alice@x.io" && !(has bobMcp "g-alice"))]
  -- An administrator sees everything.
  let adminList ← run ctx (some admin) actorsList
  let adminIssue ← run ctx (some admin) issueRoute
  out := out ++ [
    ("admin sees every email and provider id",
      has adminList "alice@x.io" && has adminList "gh-alice" && has adminList "gh-bob"),
    ("admin sees the assignee's provider ids in the issue detail", has adminIssue "gh-alice")]
  -- Linked OpenID Connect identities: one route, for administrators only — not even the actor
  -- themself, and not inside any actor record.
  let identRoute := ["actors", toString alice.id.val, "identities"]
  let isForbidden (r : Except ApiError Json) : Bool :=
    match r with | .error (.forbidden _) => true | _ => false
  let adminIdent ← run ctx (some admin) identRoute
  out := out ++ [
    ("admin lists an actor's identities",
      has adminIdent "g-alice" && has adminIdent googleIssuer && !(has adminIdent "g-bob")),
    ("admin's actor list carries no OpenID Connect subject",
      !(has adminList "g-alice") && !(has adminList "g-bob")),
    ("anonymous may not list identities", isForbidden (← run ctx none identRoute)),
    ("a non-admin may not list another's identities", isForbidden (← run ctx (some bob) identRoute)),
    ("an actor may not list their own identities", isForbidden (← run ctx (some alice) identRoute)),
    ("a non-admin may not unlink one",
      isForbidden (← run ctx (some alice) identRoute .delete))]
  -- Private mode: unchanged — no session, no answer; a signed-in reader gets what they did before.
  let priv := { ctx with config := { ctx.config with privateMode := true } }
  let isUnauthorized (r : Except ApiError Json) : Bool :=
    match r with | .error (.unauthorized _) => true | _ => false
  out := out ++ [
    ("private: anonymous /actors is 401", isUnauthorized (← run priv none actorsList)),
    ("private: anonymous /actors/{id} is 401", isUnauthorized (← run priv none aliceRoute)),
    ("private: anonymous issue detail is 401", isUnauthorized (← run priv none issueRoute)),
    ("private: signed-in reader sees emails", has (← run priv (some bob) actorsList) "alice@x.io"),
    ("private: admin sees provider ids", has (← run priv (some admin) actorsList) "gh-alice")]
  pure out

/-! ## OpenID Connect

A test key pair of each kind (generated once with OpenSSL; private halves here only to mint
tokens), tokens minted with them, and an in-process fake provider behind `AppContext.http` for the
whole callback. -/

private def testRsaN : Nat := 0xbc1377c952a391f13c2d002948dc15b4214ad39b4fc06b82244167d44b75da950201b00c791e53057571009110e4d0bd21d2ab6a9509b305c7b18764b614c11b8e8f317fc9e628d128ea3917e7d1693794010f01cfccf7105f1c3fe5406c9ade8518fac437fe5829b800b6ee306b7f1a5f2c9af7f54ca19b4e4c61fbebff0a4c4dc3b1704f97e8297cfd2dbeb01f0219cee10cb939d0827eba0709f51e342877817319100282ef67d249276c32866ff3eaf68b9f406a1e2011e371ab455282b42679c1c6f86661c08b9f02b8712fe0131fb7d558a618a89062dbb05fcc9b563b4ce39ebae838211aa93f981e381287d876b86193c15a3a39adf5eecd56054dc1
private def testRsaD : Nat := 0x5822e767b90a5e4226691042489a9ab12748e1914ef6656b3f82471dfd9ee5281f209b57bd0ab0ed45f406c7f49ac6175bda55ea449d9eff7e6d7b7d7eb68b2856ce53ec06b98d37376d4c041fe6cadff8c3e63c7b1d1a4ad9c76b4a0bbed9749dfaeec93554440c88e60cd3e26cfdcb65fe8940d9fb67605879031203ae292c7911a1eea805bd914411e7fbe00d136f8fcdd4d6ff1bcf6551fbf2fa7a70090ed2252564ec3cae73e312875cd451cdc7e5f1906999c25b5a77cd495e8cce467f08ea6ec83e05309624bffaf2e500af77c97d75303386c72815c5783f1c5c659b465d525cd1073f04ab2770b4e49aa95b544f99fbd2725ccc7157de41828f03e1
private def testEcD : Nat := 0xa9206236598cfb340ff5d17354c508e99a1b124716629e0e8efebf5218926892
private def testEcX : Nat := 0x3dad87e08a71034751744c214a27404c7e514495521ab6c8e2e46ebf5e5376c3
private def testEcY : Nat := 0x7dc0545489991bf667c67499dc1c49676680b67cd017487db0b2298846324b01

/-- Tokens OpenSSL signed with the two test keys (`openssl dgst -sha256 -sign`), over
    `{"iss":"https://op.example","sub":"alice","aud":"taxis","exp":2000000000,"iat":1700000000,
    "nonce":"n-0S6"}`: the verifiers checked against an implementation that is not ours. -/
private def opensslRs256 : String := "eyJhbGciOiJSUzI1NiIsImtpZCI6InJzYTEiLCJ0eXAiOiJKV1QifQ.eyJpc3MiOiJodHRwczovL29wLmV4YW1wbGUiLCJzdWIiOiJhbGljZSIsImF1ZCI6InRheGlzIiwiZXhwIjoyMDAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsIm5vbmNlIjoibi0wUzYifQ.lIDKpbrjJ26cgCy47IzXZa-Y-4tKnr16Ry4-dgeVOpNBDkbuWNKfl1MARhcODHmiLhzNno8OPE_p65MVxlIyYqmEXCuTBSWwa4PcikTdeujbWmV5kVfYrT5-LNMyY6kjYjc_9f-v6UjzUpMEq4bKNnoHmZ2FtJok37C976mpQdq2eVlc7GHvREP6_QayBGjx5W-L_WVZJb76_SnENSqb5p6R8WX5hTzvXYLR8-lwxfODjI3vh7rR6nHdLzl0620OHjilEu7f3FYQiS6K_pKkv8sL2zml7R1ee_PJnxozws0wzNgu9hlkvTVatPMIut-a_Zi-b1q98PmcN3PatMazbQ"
private def opensslEs256 : String := "eyJhbGciOiJFUzI1NiIsImtpZCI6ImVjMSIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJodHRwczovL29wLmV4YW1wbGUiLCJzdWIiOiJhbGljZSIsImF1ZCI6InRheGlzIiwiZXhwIjoyMDAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsIm5vbmNlIjoibi0wUzYifQ.AGiMfM6kXXMYht1u2ZHkrL5V7io6bPvLrS_eg6Yao3SMB5qzLqV1HyhGg2Wu7IZg5E3XFBG5VkJGEZCkRiYXOw"

private def b64Json (j : Json) : String := Crypto.base64UrlEncode j.compress.toUTF8

private def jwsHeader (alg kid : String) : String :=
  b64Json (Json.mkObj [("alg", Json.str alg), ("kid", Json.str kid), ("typ", "JWT")])

private def mintRs256 (kid : String) (claims : Json) (n := testRsaN) (d := testRsaD) : String :=
  let si := s!"{jwsHeader "RS256" kid}.{b64Json claims}"
  s!"{si}.{Crypto.base64UrlEncode (Crypto.rsaSignSha256 n d si.toUTF8)}"

private def mintEs256 (kid : String) (claims : Json) (d := testEcD) : String :=
  let si := s!"{jwsHeader "ES256" kid}.{b64Json claims}"
  -- A nonce derived from the message: deterministic, and different per token.
  let k := Crypto.natOfBytes (Crypto.sha256 (si ++ "k").toUTF8) % Crypto.P256.n
  s!"{si}.{Crypto.base64UrlEncode (Crypto.P256.sign d k si.toUTF8)}"

private def b64Nat (n : Nat) (len : Nat := Crypto.byteLength n) : String :=
  Crypto.base64UrlEncode (Crypto.bytesOfNat n len)

private def rsaJwk (kid : String) (n := testRsaN) : Json :=
  Json.mkObj [("kty", "RSA"), ("kid", Json.str kid), ("use", "sig"), ("alg", "RS256"),
    ("n", Json.str (b64Nat n)), ("e", Json.str (b64Nat 65537))]

private def ecJwk (kid : String) (x := testEcX) (y := testEcY) : Json :=
  Json.mkObj [("kty", "EC"), ("kid", Json.str kid), ("crv", "P-256"),
    ("x", Json.str (b64Nat x 32)), ("y", Json.str (b64Nat y 32))]

private def testClaims (iss := "https://op.example") (aud : Json := "taxis") (sub := "alice")
    (exp : Int := 2000000000) (iat : Int := 1700000000) (nonce : Option String := some "n-0S6")
    (extra : List (String × Json) := []) : Json :=
  Json.mkObj ([("iss", Json.str iss), ("sub", Json.str sub), ("aud", aud), ("exp", toJson exp),
    ("iat", toJson iat)] ++ (nonce.map fun n => [("nonce", Json.str n)]).getD [] ++ extra)

private def isOk (e : Except ε α) : Bool := match e with | .ok _ => true | .error _ => false

private def mentions (haystack needle : String) : Bool := (haystack.splitOn needle).length > 1

/-- Percent-decode a query component. -/
private def pctDecode (s : String) : String := Id.run do
  let bytes := s.toUTF8
  let hex (b : UInt8) : Nat :=
    if b ≥ 48 && b ≤ 57 then (b - 48).toNat else if b ≥ 97 then (b - 87).toNat else (b - 55).toNat
  let mut out := ByteArray.empty
  let mut i := 0
  while i < bytes.size do
    if bytes[i]! == 37 && i + 2 < bytes.size then
      out := out.push (UInt8.ofNat (hex bytes[i+1]! * 16 + hex bytes[i+2]!)); i := i + 3
    else if bytes[i]! == 43 then out := out.push 32; i := i + 1
    else out := out.push bytes[i]!; i := i + 1
  return (String.fromUTF8? out).getD ""

/-- The parameters of a query string or form body. -/
private def parseQuery (q : String) : List (String × String) :=
  (q.splitOn "&").filterMap fun kv => match kv.splitOn "=" with
    | [k, v] => some (pctDecode k, pctDecode v)
    | _ => none

private def testKeys : Array Oidc.Jwk :=
  Oidc.parseJwks (Json.mkObj [("keys", Json.arr #[rsaJwk "rsa1", ecJwk "ec1"])])

private def testExpect : Oidc.Expect :=
  { issuers := #["https://op.example"], clientId := "taxis", nonce := "n-0S6", now := 1800000000 }

private def verifyTest (t : String) : Except Oidc.SigError Oidc.Claims :=
  Oidc.verifyIdToken testKeys testExpect t

private def refusedWith (t : String) (needle : String) : Bool :=
  match verifyTest t with
  | .ok _ => false
  | .error err => mentions err.message needle

private def unknownKeyIs (r : Except Oidc.SigError Oidc.Claims) (kid : String) : Bool :=
  match r with | .error (.unknownKey k) => k == some kid | _ => false

/-- A check run once with an RS256-signing `mint` and once with an ES256-signing one. -/
private def bothAlgs (name : String) (f : (Json → String) → Bool) : List (String × Bool) :=
  [(s!"RS256: {name}", f (mintRs256 "rsa1")), (s!"ES256: {name}", f (mintEs256 "ec1"))]

private def idTokenChecks : List (String × Bool) :=
  let tamper (t : String) : String :=
    match t.splitOn "." with
    | [h, _, sig] => s!"{h}.{b64Json (testClaims (sub := "mallory"))}.{sig}"
    | _ => t
  let hmacConfusion :=
    let si := s!"{jwsHeader "HS256" "rsa1"}.{b64Json (testClaims)}"
    let pub := Crypto.bytesOfNat testRsaN (Crypto.byteLength testRsaN)
    s!"{si}.{Crypto.base64UrlEncode (Crypto.hmacSha256 pub si.toUTF8)}"
  let algNone := s!"{b64Json (Json.mkObj [("alg", "none")])}.{b64Json (testClaims)}."
  [("OpenSSL's RS256 token verifies", isOk (verifyTest opensslRs256)),
   ("OpenSSL's ES256 token verifies", isOk (verifyTest opensslEs256)),
   ("OpenSSL's tokens carry the subject",
     (verifyTest opensslRs256).toOption.map (·.sub) == some "alice"
       && (verifyTest opensslEs256).toOption.map (·.sub) == some "alice"),
   ("both test keys are read from a JWKS", testKeys.size == 2),
   ("the test EC key is the public half of its private scalar",
     Crypto.P256.publicKey testEcD == (testEcX, testEcY))] ++
  bothAlgs "a valid token verifies" (fun mint => isOk (verifyTest (mint testClaims))) ++
  bothAlgs "wrong aud is refused" (fun mint =>
    refusedWith (mint (testClaims (aud := "someone-else"))) "another client") ++
  bothAlgs "aud as an array containing us is accepted" (fun mint =>
    isOk (verifyTest (mint (testClaims (aud := Json.arr #["taxis"]))))) ++
  bothAlgs "several audiences without azp are refused" (fun mint =>
    refusedWith (mint (testClaims (aud := Json.arr #["taxis", "other"]))) "azp") ++
  bothAlgs "a foreign azp is refused" (fun mint =>
    refusedWith (mint (testClaims (extra := [("azp", "other")]))) "azp") ++
  bothAlgs "wrong iss is refused" (fun mint =>
    refusedWith (mint (testClaims (iss := "https://evil.example"))) "issuer") ++
  bothAlgs "an expired token is refused" (fun mint =>
    refusedWith (mint (testClaims (exp := 1800000000 - 61))) "expired") ++
  bothAlgs "expiry within the leeway is accepted" (fun mint =>
    isOk (verifyTest (mint (testClaims (exp := 1800000000 - 30))))) ++
  bothAlgs "a token issued in the future is refused" (fun mint =>
    refusedWith (mint (testClaims (iat := 1800000000 + 120))) "future") ++
  bothAlgs "a nonce mismatch is refused" (fun mint =>
    refusedWith (mint (testClaims (nonce := some "other"))) "nonce") ++
  bothAlgs "a missing nonce is refused" (fun mint =>
    refusedWith (mint (testClaims (nonce := none))) "nonce") ++
  bothAlgs "a changed payload fails the signature" (fun mint =>
    refusedWith (tamper (mint testClaims)) "signature") ++
  [("RS256 signed by another key fails",
     refusedWith (mintRs256 "rsa1" testClaims (d := testRsaD + 2)) "signature"),
   ("ES256 signed by another key fails",
     refusedWith (mintEs256 "ec1" testClaims (d := testEcD + 1)) "signature"),
   ("alg none is refused", refusedWith algNone "not accepted"),
   ("HS256 with the public key as secret is refused", refusedWith hmacConfusion "not accepted"),
   ("an RS256 header on an ES256 key is not tried with it",
     unknownKeyIs (verifyTest (mintRs256 "ec1" testClaims)) "ec1"),
   ("an unknown kid asks for the keys again",
     unknownKeyIs (verifyTest (mintEs256 "rotated" testClaims)) "rotated"),
   ("a token that is not three parts is refused", !isOk (verifyTest "abc.def")),
   ("email and email_verified are read",
     (verifyTest (mintEs256 "ec1" (testClaims (extra := [("email", "a@op.example"),
       ("email_verified", true), ("name", "Alice")])))).toOption ==
       some { issuer := "https://op.example", sub := "alice", email := some "a@op.example",
              emailVerified := true, name := some "Alice" }),
   ("a string email_verified is read", Oidc.readVerified (Json.mkObj [("email_verified", "true")]))]

/-- Signatures, tokens and encodings that are malformed rather than merely wrong: each must be
    refused by the check meant for it, not by luck further on. -/
private def malformedChecks : List (String × Bool) :=
  let es := mintEs256 "ec1" testClaims
  let rs := mintRs256 "rsa1" testClaims
  let partsOf (t : String) := t.splitOn "."
  let signingInput (t : String) := ".".intercalate ((partsOf t).take 2)
  let sigOf (t : String) := (Crypto.base64UrlDecode? ((partsOf t)[2]!)).getD ByteArray.empty
  let withSig (t : String) (sig : ByteArray) := s!"{signingInput t}.{Crypto.base64UrlEncode sig}"
  let n := Crypto.P256.n
  let r := Crypto.natOfBytes ((sigOf es).extract 0 32)
  let s := Crypto.natOfBytes ((sigOf es).extract 32 64)
  let ecSig (r s : Nat) := Crypto.bytesOfNat r 32 ++ Crypto.bytesOfNat s 32
  let ecVerifies (sig : ByteArray) :=
    Crypto.P256.verify testEcX testEcY (signingInput es).toUTF8 sig
  let rsaKey : Crypto.RsaPublicKey := { n := testRsaN, e := 65537 }
  let rsaVerifies (key : Crypto.RsaPublicKey) (sig : ByteArray) :=
    Crypto.rsaVerifySha256 key (signingInput rs).toUTF8 sig
  let k := Crypto.byteLength testRsaN
  let rsaE (e : Nat) := Oidc.parseJwks (Json.mkObj [("keys", Json.arr #[
    Json.mkObj [("kty", "RSA"), ("kid", "e"), ("n", Json.str (b64Nat testRsaN)), ("e", Json.str (b64Nat e))]])])
  let withHeader (h : Json) :=
    let si := s!"{b64Json h}.{b64Json testClaims}"
    s!"{si}.{Crypto.base64UrlEncode (Crypto.rsaSignSha256 testRsaN testRsaD si.toUTF8)}"
  let raw (s : String) := Crypto.base64UrlEncode s.toUTF8
  let (h, p, sig) := match partsOf rs with | [h, p, sig] => (h, p, sig) | _ => ("", "", "")
  [("ECDSA: the signature as minted verifies", ecVerifies (ecSig r s)),
   ("ECDSA: r = 0 is refused", !ecVerifies (ecSig 0 s)),
   ("ECDSA: s = 0 is refused", !ecVerifies (ecSig r 0)),
   ("ECDSA: r = n is refused", !ecVerifies (ecSig n s)),
   ("ECDSA: s = n is refused", !ecVerifies (ecSig r n)),
   ("ECDSA: r + n (the same r mod n) is refused",
     r + n ≥ 2 ^ 256 || !ecVerifies (ecSig (r + n) s)),
   ("ECDSA: s ≥ n is refused", !ecVerifies (ecSig r (2 ^ 256 - 1))),
   ("ES256: a 63-byte signature is refused", refusedWith (withSig es ((sigOf es).extract 1 64)) "signature"),
   ("ES256: a 65-byte signature is refused",
     refusedWith (withSig es (ByteArray.mk #[0] ++ sigOf es)) "signature"),
   ("ES256: a DER-encoded signature length is refused",
     refusedWith (withSig es (ByteArray.mk (Array.replicate 70 1))) "signature"),
   ("RSA: the signature as minted verifies", rsaVerifies rsaKey (sigOf rs)),
   ("RSA: a signature one byte short is refused", !rsaVerifies rsaKey ((sigOf rs).extract 1 k)),
   ("RSA: a signature with a leading zero byte added is refused",
     !rsaVerifies rsaKey (ByteArray.mk #[0] ++ sigOf rs)),
   ("RSA: s = n is refused", !rsaVerifies rsaKey (Crypto.bytesOfNat testRsaN k)),
   ("RSA: s ≥ n is refused", !rsaVerifies rsaKey (Crypto.bytesOfNat (2 ^ (8 * k) - 1) k)),
   ("RSA: s + n (the same s mod n) is refused",
     !rsaVerifies rsaKey (Crypto.bytesOfNat (Crypto.natOfBytes (sigOf rs) + testRsaN) k)),
   ("RSA: an even e is refused", !rsaVerifies { rsaKey with e := 65536 } (sigOf rs)),
   ("RSA: e = 1 is refused", !rsaVerifies { rsaKey with e := 1 } (sigOf rs)),
   ("JWKS: an RSA key with an even e is skipped", (rsaE 65536).isEmpty),
   ("JWKS: an RSA key with e = 1 is skipped", (rsaE 1).isEmpty),
   ("JWKS: an RSA key with e = 3 is read", (rsaE 3).size == 1),
   ("JWS: two parts are refused", refusedWith s!"{h}.{p}" "three"),
   ("JWS: four parts are refused", refusedWith s!"{h}.{p}.{sig}.{sig}" "three"),
   ("JWS: bad base64 in the header is refused", refusedWith s!"{h}!.{p}.{sig}" "header encoding"),
   ("JWS: bad base64 in the payload is refused", refusedWith s!"{h}.{p}=.{sig}" "payload encoding"),
   ("JWS: bad base64 in the signature is refused", refusedWith s!"{h}.{p}.{sig}+" "signature encoding"),
   ("JWS: a header that is not JSON is refused", refusedWith s!"{raw "not json"}.{p}.{sig}" "malformed JWS header"),
   ("JWS: a payload that is not JSON is refused", refusedWith s!"{h}.{raw "{nope"}.{sig}" "malformed JWS payload"),
   ("JWS: a header that is not UTF-8 is refused",
     refusedWith s!"{Crypto.base64UrlEncode (ByteArray.mk #[0xff, 0xfe])}.{p}.{sig}" "header encoding"),
   ("JWS: a crit header is refused, even correctly signed",
     refusedWith (withHeader (Json.mkObj [("alg", "RS256"), ("kid", "rsa1"), ("crit", Json.arr #["exp"]), ("exp", 1)]))
       "critical"),
   ("JWS: a kid naming an RSA key on an ES256 token is not tried with it",
     unknownKeyIs (verifyTest (mintEs256 "rsa1" testClaims)) "rsa1"),
   ("base64url: a non-canonical final character is refused",
     (Crypto.base64UrlDecode? "YR").isNone && (Crypto.base64UrlDecode? "YWJ").isNone
       && (Crypto.base64UrlDecode? "YQ").map (·.toList) == some [0x61]
       && (Crypto.base64UrlDecode? "YWI").map (·.toList) == some [0x61, 0x62]),
   ("JWS: a signature re-spelled with non-zero trailing bits is refused",
     -- 256 bytes are 342 characters, the last carrying 2 bits of the signature and 4 spare ones
     -- (so it is one of A, Q, g, w); set the lowest spare bit.
     let last := sig.toList.getLast!
     let bumped := if last == 'A' then 'B' else if last == 'Q' then 'R' else if last == 'g' then 'h'
       else if last == 'w' then 'x' else last
     bumped != last &&
       refusedWith s!"{h}.{p}.{String.ofList (sig.toList.dropLast ++ [bumped])}" "signature encoding")] ++
  bothAlgs "a token not valid yet (nbf) is refused" (fun mint =>
    refusedWith (mint (testClaims (extra := [("nbf", toJson (1800000000 + 120 : Int))]))) "nbf") ++
  bothAlgs "nbf within the leeway is accepted" (fun mint =>
    isOk (verifyTest (mint (testClaims (extra := [("nbf", toJson (1800000000 + 30 : Int))])))))

/-- What outbound requests to a provider are held to. -/
private def outboundChecks : List (String × Bool) :=
  let cc (url : String) := Http.curlConfig "GET" url (limits := Http.Limits.outbound url)
  let has (c l : String) := (c.splitOn "\n").contains l
  [("outbound: https only, on redirects too",
     has (cc "https://op.example/jwks") "proto = \"=https\""
       && has (cc "https://op.example/jwks") "proto-redir = \"=https\""),
   ("outbound: bounded in time and size",
     has (cc "https://op.example/jwks") "max-time = \"10\""
       && has (cc "https://op.example/jwks") "max-filesize = \"1048576\""),
   ("outbound: plain http to a non-loopback host is not allowed",
     has (cc "http://op.example/jwks") "proto = \"=https\""),
   ("outbound: a loopback provider may be plain http, but not redirect to it",
     !has (cc "http://localhost:9000/jwks") "proto = \"=https\""
       && has (cc "http://localhost:9000/jwks") "proto-redir = \"=https\""),
   ("outbound: localhost.evil.example is not loopback",
     has (cc "http://localhost.evil.example/jwks") "proto = \"=https\""),
   ("outbound: user information before a host is not loopback",
     has (cc "http://localhost:1@evil.example/") "proto = \"=https\""
       && has (cc "http://127.0.0.1@evil.example/") "proto = \"=https\""
       && has (cc "http://localhost:@evil.example/x") "proto = \"=https\""),
   ("outbound: loopback is read off the host, ports and all",
     Http.isLoopbackHttp "http://localhost" && Http.isLoopbackHttp "http://127.0.0.1:8080/x?y#z"
       && Http.isLoopbackHttp "http://[::1]:9000/" && Http.isLoopbackHttp "HTTP://LOCALHOST/"
       && !Http.isLoopbackHttp "http://localhost:80x/" && !Http.isLoopbackHttp "http://localhost\\@evil.example/"
       && !Http.isLoopbackHttp "http://127.0.0.1.evil.example/" && !Http.isLoopbackHttp "https://localhost/"
       && !Http.isLoopbackHttp "http://localhost%40evil.example/"),
   ("plugins and the CLI are not bounded", !mentions (Http.curlConfig "GET" "http://h/x") "proto"),
   ("discovery: the RFC 9207 iss parameter flag is read",
     let disco (v : Option Bool) := Json.mkObj ([("issuer", Json.str "https://p.example"),
       ("authorization_endpoint", "https://p.example/a"), ("token_endpoint", "https://p.example/t"),
       ("jwks_uri", "https://p.example/j")] ++ (v.map fun b => [("authorization_response_iss_parameter_supported", Json.bool b)]).getD [])
     let flag (v : Option Bool) := (Oidc.Discovery.parse "https://p.example" (disco v)).toOption.map (·.issParameterSupported)
     flag (some true) == some true && flag (some false) == some false && flag none == some false)]

private def jwksChecks : List (String × Bool) :=
  let parse (k : Json) := Oidc.parseJwks (Json.mkObj [("keys", Json.arr #[k])])
  [("JWKS: a symmetric key is skipped",
     (parse (Json.mkObj [("kty", "oct"), ("k", "c2VjcmV0")])).isEmpty),
   ("JWKS: an encryption key is skipped", (parse ((ecJwk "e").setObjVal! "use" "enc")).isEmpty),
   ("JWKS: an RSA key under 2048 bits is skipped",
     (parse (rsaJwk "small" (n := testRsaN % (2 ^ 1024) + 1))).isEmpty),
   ("JWKS: an EC point off the curve is skipped", (parse (ecJwk "bad" (y := testEcY + 1))).isEmpty),
   ("JWKS: a key whose alg disagrees with its type is skipped",
     (parse ((ecJwk "e").setObjVal! "alg" "RS256")).isEmpty)]

private def discoveryChecks : List (String × Bool) :=
  let disco := Json.mkObj [("issuer", "https://pyle.example"),
    ("authorization_endpoint", "https://pyle.example/authorize"),
    ("token_endpoint", "https://pyle.example/token"), ("jwks_uri", "https://pyle.example/jwks"),
    ("userinfo_endpoint", "https://pyle.example/userinfo"),
    ("code_challenge_methods_supported", Json.arr #["S256"]),
    ("token_endpoint_auth_methods_supported", Json.arr #["client_secret_basic", "client_secret_post", "none"])]
  let discoWith (k : String) (v : Json) := disco.setObjVal! k v
  let discoWithout (k : String) := match disco with
    | .obj kvs => Json.obj (kvs.erase k)
    | j => j
  let parse := Oidc.Discovery.parse "https://pyle.example"
  [("discovery: a document is read",
     match parse disco with
     | .ok d => d.tokenEndpoint == "https://pyle.example/token" && d.jwksUri == "https://pyle.example/jwks"
         && d.userinfoEndpoint == some "https://pyle.example/userinfo"
         && d.tokenEndpointAuthMethods.contains "none"
     | .error _ => false),
   ("discovery: the URL is under .well-known",
     Oidc.discoveryUrl "https://pyle.example" == "https://pyle.example/.well-known/openid-configuration"
       && Oidc.discoveryUrl "https://pyle.example/" == "https://pyle.example/.well-known/openid-configuration"),
   ("discovery: another issuer's document is refused",
     !isOk (Oidc.Discovery.parse "https://other.example" disco)),
   ("discovery: a missing token endpoint is refused", !isOk (parse (discoWithout "token_endpoint"))),
   ("discovery: a plain-http endpoint is refused",
     !isOk (parse (discoWith "jwks_uri" "http://pyle.example/jwks"))),
   ("discovery: a provider without S256 is refused",
     !isOk (parse (discoWith "code_challenge_methods_supported" (Json.arr #["plain"])))),
   ("discovery: auth methods default to client_secret_basic",
     (parse (discoWithout "token_endpoint_auth_methods_supported")).toOption.map
       (·.tokenEndpointAuthMethods) == some #["client_secret_basic"])]

private def oidcMiscChecks : List (String × Bool) :=
  let entry (kvs : List (String × Json)) := OidcProvider.ofJson "t" (Json.mkObj kvs)
  [("PKCE: the S256 challenge of a known verifier",
     Oidc.pkceChallenge "dBjftJeZ4CVP-mB92K1uhbF2ZhjqJ8RCpY4zh9Z7gJA" == "Xl6LeBcxFB3I626zWsjqFccP6c5OOtAIrDcoRmkzVCQ"),
   ("base64url round-trips",
     (Crypto.base64UrlDecode? (Crypto.base64UrlEncode "any carnal pleasure.".toUTF8)).map (·.toList)
       == some "any carnal pleasure.".toUTF8.toList),
   ("base64url refuses padding and foreign characters",
     (Crypto.base64UrlDecode? "YQ==").isNone && (Crypto.base64UrlDecode? "a+b/").isNone),
   ("base64 pads", Crypto.base64Encode "any carnal pleas".toUTF8 == "YW55IGNhcm5hbCBwbGVhcw=="),
   ("a provider entry is read",
     match entry [("name", "pyle"), ("issuer", "https://pyle.example"), ("clientId", "taxis"),
         ("scopes", Json.arr #["email"])] with
     | .ok p => p.label == "pyle" && p.clientSecret.isNone && p.scopes == #["openid", "email"]
         && !p.linkVerifiedEmail && p.callbackPath == "/auth/oidc/pyle/callback"
     | .error _ => false),
   ("a provider entry with a mistyped key is refused",
     !isOk (entry [("name", "pyle"), ("issuer", "https://pyle.example"), ("clientId", "taxis"),
         ("clientSecert", "s")])),
   ("a provider name with a slash is refused",
     !isOk (entry [("name", "a/b"), ("issuer", "https://pyle.example"), ("clientId", "taxis")])),
   ("a plain-http issuer is refused",
     !isOk (entry [("name", "x"), ("issuer", "http://pyle.example"), ("clientId", "taxis")])),
   ("a public client sends its id in the form and no secret",
     let d : Oidc.Discovery := { issuer := "i", authorizationEndpoint := "a", tokenEndpoint := "t", jwksUri := "j" }
     let (form, hdrs) := tokenRequest { name := "p", label := "p", issuer := "i", clientId := "cid" } d "r" "c" "v"
     mentions form "client_id=cid" && !mentions form "secret" && hdrs.all (·.1 != "Authorization")),
   ("a confidential client uses client_secret_post where that is all the provider takes",
     let d : Oidc.Discovery := { issuer := "i", authorizationEndpoint := "a", tokenEndpoint := "t",
                                 jwksUri := "j", tokenEndpointAuthMethods := #["client_secret_post"] }
     let (form, hdrs) := tokenRequest { name := "p", label := "p", issuer := "i", clientId := "cid",
                                        clientSecret := some "sec" } d "r" "c" "v"
     mentions form "client_secret=sec" && hdrs.all (·.1 != "Authorization"))]

/-- Linking by `(iss, sub)`, sign-ins under way, and the migration of `google_sub`. -/
private def oidcDbChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-oidc-db-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  -- A database as the previous schema left it: Google links in `actors.google_sub`.
  let db ← Db.connect path
  db.exec "CREATE TABLE actors (id INTEGER PRIMARY KEY AUTOINCREMENT, email TEXT NOT NULL UNIQUE,
    display_name TEXT NOT NULL, google_sub TEXT UNIQUE, github_id TEXT UNIQUE,
    admin INTEGER NOT NULL DEFAULT 0, bot INTEGER NOT NULL DEFAULT 0);
    INSERT INTO actors (email, display_name, google_sub) VALUES ('old@x.io', 'Old', 'g-old');
    INSERT INTO actors (email, display_name, github_id) VALUES ('gh@x.io', 'GitHub only', '42');"
  Db.migrate db
  let old := (← getActorByEmail db "old@x.io").get!
  let migrated ← getIdentity db googleIssuer "g-old"
  let mut out : List (String × Bool) := [
    ("migration: a Google link becomes an identity",
      migrated.map (·.actorId) == some old.id && migrated.map (·.provider) == some "google"),
    ("migration: the GitHub-only actor is untouched",
      ((← getActorByEmail db "gh@x.io").bind (·.githubId)) == some "42")]
  let googleSignIn : SignInClaims :=
    { provider := "google", issuer := googleIssuer, subject := "g-old", email := some "old@x.io",
      emailVerified := true }
  out := out ++ [("migration: the migrated Google user signs in as before",
    match ← signInIdentity db googleSignIn true with
    | .ok (a, .known) => a.id == old.id
    | _ => false)]
  Db.migrate db
  out := out ++ [("migration: running again adds nothing", (← listIdentities db old.id).size == 1)]
  let _ ← unlinkIdentity db old.id googleIssuer "g-old"
  Db.migrate db
  out := out ++ [("migration: an unlinked identity is not brought back",
    (← getIdentity db googleIssuer "g-old").isNone)]
  -- Linking.
  let pyle (sub : String) (email : Option String := none) (verified := true) : SignInClaims :=
    { provider := "pyle", issuer := "https://pyle.example", subject := sub, email,
      emailVerified := verified, name := some "Pat" }
  let created ← signInIdentity db (pyle "p-1" (some "pat@x.io")) false
  let again ← signInIdentity db (pyle "p-1" (some "renamed@x.io")) false
  let sameSubOtherIssuer ← signInIdentity db
    { pyle "p-1" (some "pat2@x.io") with issuer := "https://other.example" } false
  let patId := match created with | .ok (a, _) => some a.id | _ => none
  out := out ++ [
    ("a first sign-in creates an actor",
      match created with | .ok (a, .created) => a.email == "pat@x.io" && a.displayName == "Pat" | _ => false),
    ("the same (iss, sub) signs in as the same actor, whatever the email says now",
      match again with | .ok (a, .known) => some a.id == patId | _ => false),
    ("the same sub from another issuer is another person",
      match sameSubOtherIssuer with | .ok (a, .created) => some a.id != patId | _ => false)]
  let existing ← createActor db { email := "eve@x.io", displayName := "Eve" }
  out := out ++ [
    ("a matching email is not linked unless the provider allows it",
      !isOk (← signInIdentity db (pyle "p-eve" (some "eve@x.io")) false)),
    ("an unverified email is never linked",
      !isOk (← signInIdentity db (pyle "p-eve" (some "eve@x.io") (verified := false)) true)),
    ("an unverified email creates no actor",
      !isOk (← signInIdentity db (pyle "p-new" (some "new@x.io") (verified := false)) false)),
    ("no email creates no actor", !isOk (← signInIdentity db (pyle "p-none") false)),
    ("a verified email is linked where the provider allows it",
      match ← signInIdentity db (pyle "p-eve" (some "eve@x.io")) true with
      | .ok (a, .linked) => a.id == existing.id | _ => false)]
  -- Linking another account to a signed-in actor, which is how a GitHub-only account gains one.
  let ghOnly := (← getActorByEmail db "gh@x.io").get!
  out := out ++ [
    ("an identity is linked to the actor that asked",
      match ← signInIdentity db (pyle "p-gh") false (linkTo := some ghOnly.id) with
      | .ok (a, .linked) => a.id == ghOnly.id | _ => false),
    ("after which it signs in as that actor",
      match ← signInIdentity db (pyle "p-gh") false with
      | .ok (a, .known) => a.id == ghOnly.id | _ => false),
    ("an identity linked to someone else is not moved",
      !isOk (← signInIdentity db (pyle "p-1") false (linkTo := some ghOnly.id)))]
  let one := (← listIdentities db existing.id).size
  let linkedSecond ← signInIdentity db { pyle "p-eve" with issuer := googleIssuer } false
    (linkTo := some existing.id)
  out := out ++ [("an actor may hold several identities",
    one == 1 && isOk linkedSecond && (← listIdentities db existing.id).size == 2)]
  -- Sign-ins under way are good once, and not for ever.
  let login : OidcLogin := { provider := "pyle", nonce := "n", verifier := "v", binding := "b",
                             linkActorId := none }
  let _ ← createOidcLogin db "state-1" login "192.0.2.1"
  let first ← takeOidcLogin db "state-1"
  let second ← takeOidcLogin db "state-1"
  let _ ← createOidcLogin db "state-old" login "192.0.2.1"
  db.exec "UPDATE oidc_logins SET created_at = unixepoch() - 3600 WHERE state = 'state-old'"
  out := out ++ [
    ("a state is taken once", first.map (·.nonce) == some "n" && second.isNone),
    ("an unknown state is nothing", (← takeOidcLogin db "never").isNone),
    ("a stale state is refused", (← takeOidcLogin db "state-old").isNone)]
  -- Anyone may start a sign-in, so how many one client can have under way at once is bounded —
  -- and reaching that bound is that client's problem alone.
  for k in [0:maxPendingLoginsPerClient] do
    let _ ← createOidcLogin db s!"busy-{k}" login "198.51.100.7"
  let refused ← createOidcLogin db "one-too-many" login "198.51.100.7"
  let other ← createOidcLogin db "someone-else" login "198.51.100.8"
  let otherProvider ← createOidcLogin db "other-provider" { login with provider := "google" } "198.51.100.7"
  db.exec "UPDATE oidc_logins SET created_at = unixepoch() - 3600 WHERE state LIKE 'busy-%'"
  let afterExpiry ← createOidcLogin db "after-expiry" login "198.51.100.7"
  out := out ++ [
    ("one client gets no more sign-ins under way than its bound",
      !refused && (← takeOidcLogin db "one-too-many").isNone),
    ("another client still signs in when one is at its bound",
      other && (← takeOidcLogin db "someone-else").isSome),
    ("the bound is per provider", otherProvider && (← takeOidcLogin db "other-provider").isSome),
    ("expired sign-ins make room again", afterExpiry && (← takeOidcLogin db "after-expiry").isSome)]
  -- Everyone together is bounded too, by dropping the oldest rather than refusing: many clients
  -- each within their bound cannot lock out the next one.
  db.exec "DELETE FROM oidc_logins"
  let _ ← createOidcLogin db "oldest" login "192.0.2.50"
  db.exec "UPDATE oidc_logins SET created_at = unixepoch() - 300 WHERE state = 'oldest'"
  db.exec s!"WITH RECURSIVE k(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM k WHERE i < {maxPendingLogins - 1})
    INSERT INTO oidc_logins (state, provider, nonce, verifier, binding, client, created_at)
    SELECT 'flood-' || i, 'pyle', 'n', 'v', 'b', 'flood-' || i, unixepoch() - 60 FROM k"
  let full ← countOidcLogins db
  let newcomer ← createOidcLogin db "newcomer" login "192.0.2.51"
  let afterNewcomer ← countOidcLogins db
  out := out ++ [
    ("a sign-in is recorded with the table full", full == maxPendingLogins && newcomer),
    ("the table stays at its bound", afterNewcomer == maxPendingLogins),
    ("the oldest sign-in under way is the one dropped", (← takeOidcLogin db "oldest").isNone),
    ("and the new one is good", (← takeOidcLogin db "newcomer").isSome)]
  -- With a small bound, a burst keeps the table at it, the newest kept.
  db.exec "DELETE FROM oidc_logins"
  for k in [0:25] do
    let _ ← createOidcLogin db s!"burst-{k}" login s!"203.0.113.{k}" (total := 10)
  out := out ++ [
    ("a burst from many clients leaves the table at its bound",
      (← countOidcLogins db) == 10 && (← takeOidcLogin db "burst-24").isSome
        && (← takeOidcLogin db "burst-0").isNone)]
  pure out

/-- An in-process OpenID provider for `AppContext.http`: discovery, a JWKS, and a token endpoint
    that checks client authentication, the redirect URI and the PKCE verifier before it issues the
    ID token it was told to for a code. -/
private structure FakeProvider where
  issuer : String
  /-- Issued codes: the code challenge and redirect URI they are bound to, and the ID token claims. -/
  codes : IO.Ref (List (String × (String × String × Json)))
  /-- Sign with a new EC key (`ec2`) instead of the RSA key: a key rotation. -/
  rotated : IO.Ref Bool
  jwksFetches : IO.Ref Nat
  /-- Say in discovery that authorization responses name their issuer (RFC 9207). -/
  issParam : IO.Ref Bool

private def FakeProvider.http (p : FakeProvider) : HttpJson := fun method url headers body => do
  if method == "GET" && url == s!"{p.issuer}/.well-known/openid-configuration" then
    return .ok (Json.mkObj [("issuer", Json.str p.issuer),
      ("authorization_endpoint", Json.str s!"{p.issuer}/authorize"),
      ("token_endpoint", Json.str s!"{p.issuer}/token"), ("jwks_uri", Json.str s!"{p.issuer}/jwks"),
      ("code_challenge_methods_supported", Json.arr #["S256"]),
      ("authorization_response_iss_parameter_supported", Json.bool (← p.issParam.get))])
  if method == "GET" && url == s!"{p.issuer}/jwks" then
    p.jwksFetches.modify (· + 1)
    let keys := if ← p.rotated.get then #[rsaJwk "rsa1", ecJwk "ec2"] else #[rsaJwk "rsa1"]
    return .ok (Json.mkObj [("keys", Json.arr keys)])
  if method == "POST" && url == s!"{p.issuer}/token" then
    let form := parseQuery (body.getD "")
    let expectedAuth := s!"Basic {Crypto.base64Encode "taxis-client:s3cret".toUTF8}"
    unless headers.contains ("Authorization", expectedAuth) do return .error "HTTP 401: invalid_client"
    unless form.lookup "grant_type" == some "authorization_code" do return .error "HTTP 400: grant"
    let some code := form.lookup "code" | return .error "HTTP 400: no code"
    let some (challenge, redirectUri, claims) := (← p.codes.get).lookup code
      | return .error "HTTP 400: invalid_grant"
    p.codes.modify (·.filter (·.1 != code))
    unless form.lookup "redirect_uri" == some redirectUri do return .error "HTTP 400: redirect_uri"
    unless (form.lookup "code_verifier").map Oidc.pkceChallenge == some challenge do
      return .error "HTTP 400: invalid_grant (PKCE)"
    let idToken := if ← p.rotated.get then mintEs256 "ec2" claims else mintRs256 "rsa1" claims
    return .ok (Json.mkObj [("id_token", Json.str idToken), ("access_token", "at"),
                            ("token_type", "Bearer")])
  return .error s!"HTTP 404: {method} {url}"

/-- The provider approves the request it was sent: a code bound to its challenge and redirect URI. -/
private def FakeProvider.approve (p : FakeProvider) (params : List (String × String)) (code : String)
    (claims : Json) : IO Unit :=
  p.codes.modify (· ++ [(code, ((params.lookup "code_challenge").getD "",
    (params.lookup "redirect_uri").getD "", claims))])

private def runGet (ctx : AppContext) (segments : List String) (query : List (String × String))
    (cookie : Option String) (actor : Option Actor := none) : IO (Except ApiError ApiResponse) := do
  let req : Req := { method := .get, segments, query := (query.lookup ·), body := "", actor,
                     header := fun h => if h == "cookie" then cookie else none }
  (dispatch ctx req).run

private def respHeader (r : Except ApiError ApiResponse) (name : String) : Option String :=
  match r with | .ok resp => (resp.headers.find? (·.1 == name)).map (·.2) | .error _ => none

/-- Who a request is from, behind proxies or not. -/
private def clientAddrChecks : List (String × Bool) :=
  let ip (s : String) := (Http.parseIp? s).get!
  let ranges (xs : List String) := xs.toArray.map fun r => (Http.IpRange.parse? r).get!
  let key (trusted : List String) (peer : String) (xff : Array String) :=
    Http.clientKey (Http.clientAddr (ranges trusted) (ip peer) xff)
  [("client: without trusted proxies the peer is the client, whatever it forwards",
     key [] "198.51.100.7" #["203.0.113.9"] == "198.51.100.7"),
   ("client: an untrusted peer's X-Forwarded-For is not read",
     key ["127.0.0.1"] "198.51.100.7" #["203.0.113.9"] == "198.51.100.7"),
   ("client: a trusted proxy's last hop is the client",
     key ["127.0.0.1"] "127.0.0.1" #["203.0.113.9"] == "203.0.113.9"),
   ("client: what the client put in front of it is not believed",
     key ["127.0.0.1"] "127.0.0.1" #["1.2.3.4, 203.0.113.9"] == "203.0.113.9"
       && key ["127.0.0.1"] "127.0.0.1" #["1.2.3.4", "203.0.113.9"] == "203.0.113.9"),
   ("client: a chain of trusted proxies is walked, ranges included",
     key ["127.0.0.1", "10.0.0.0/8"] "127.0.0.1" #["6.6.6.6, 203.0.113.9, 10.1.2.3"] == "203.0.113.9"),
   ("client: garbage from a trusted proxy stops at the proxy",
     key ["127.0.0.1"] "127.0.0.1" #["not-an-address"] == "127.0.0.1"),
   ("client: no header from a trusted proxy leaves the proxy",
     key ["127.0.0.1"] "127.0.0.1" #[] == "127.0.0.1"),
   ("client: an IPv6 client counts as its /64",
     key [] "2001:db8:1:2:3:4:5:6" #[] == "2001:db8:1:2::/64"
       && key [] "2001:db8:1:2:ffff::1" #[] == "2001:db8:1:2::/64"),
   ("client: an IPv4-mapped address is the IPv4 address",
     key [] "::ffff:198.51.100.7" #[] == "198.51.100.7"
       && (Http.IpRange.parse? "198.51.100.0/24").get!.contains (ip "::ffff:198.51.100.7")),
   ("client: bracketed IPv6 in the header",
     key ["::1"] "::1" #["[2001:db8::1]"] == "2001:db8:0:0::/64"),
   ("client: ranges parse and check their prefix",
     (Http.IpRange.parse? "10.0.0.0/33").isNone && (Http.IpRange.parse? "nope").isNone
       && !(Http.IpRange.parse? "10.0.0.0/8").get!.contains (ip "11.0.0.1")
       && (Http.IpRange.parse? "fd00::/8").get!.contains (ip "fd12::1"))]

private def cookieValue (setCookie : Option String) : Option String :=
  setCookie.bind fun c => ((c.splitOn ";").head!.splitOn "=")[1]?

private def isUnauthorized (r : Except ApiError α) : Bool :=
  match r with | .error (.unauthorized _) => true | _ => false

/-- Start a sign-in with the fake provider, and read the redirect the way a provider reads it. -/
private def startLogin (ctx : AppContext) (cookie : Option String)
    (query : List (String × String) := []) (actor : Option Actor := none) :
    IO (Except ApiError ApiResponse × List (String × String) × Option String) := do
  let r ← runGet ctx ["auth", "oidc", "fake", "login"] query cookie actor
  let params := match respHeader r "Location" with
    | some loc => parseQuery ((loc.splitOn "?")[1]?.getD "")
    | none => []
  pure (r, params, cookieValue (respHeader r "Set-Cookie"))

/-- A local server answering `/big` with `total` bytes and `/small` with a few, both chunked and
    without a `Content-Length`; `sent` counts the bytes of `/big` it got to hand over. -/
private structure ChunkedServer where
  total : Nat
  sent : IO.Ref Nat

private instance : Std.Http.Server.Handler ChunkedServer where
  ResponseBody := Std.Http.Body.Stream
  onRequest h req := fun _ => do
    let piece := ByteArray.mk (Array.replicate 65536 (Char.toNat 'x').toUInt8)
    let big := (req.line.uri.path.toDecodedSegments.toList.filter (· ≠ "")) == ["big"]
    Std.Http.Response.ok.stream fun s => do
      if big then
        for _ in [0:h.total / piece.size] do
          s.send (Std.Http.Chunk.ofByteArray piece)
          h.sent.modify (· + piece.size)
      else
        s.send (Std.Http.Chunk.ofByteArray "\"small\"".toUTF8)

/-- Outbound requests with a size limit stop at it, also for a response that does not say its
    length up front: `curl`'s own `max-filesize` does not catch that one everywhere. -/
private def responseLimitChecks : IO (List (String × Bool)) := do
  let server : ChunkedServer := { total := 64 * 1048576, sent := ← IO.mkRef 0 }
  let addr : Std.Net.SocketAddress := .v4 { addr := Std.Net.IPv4Addr.ofParts 127 0 0 1, port := 0 }
  let http ← (Std.Http.Server.serve addr server).block
  let port := match http.localAddr with
    | some (.v4 a) => a.port
    | _ => 0
  let base := s!"http://127.0.0.1:{port}"
  let small ← Http.requestJson "GET" s!"{base}/small" (limits := Http.Limits.userUrl)
  let big ← Http.request "GET" s!"{base}/big" (limits := Http.Limits.userUrl)
  let sent ← server.sent.get
  -- The bound in Lean on its own, whether or not this `curl` stops a chunked response itself.
  let child ← IO.Process.spawn { cmd := "curl", args := #["-s", s!"{base}/big"], stdout := .piped }
  let bounded ← Http.readBounded child.stdout (some 1048576)
  child.kill
  let _ ← child.wait
  (http.shutdown).block
  pure [
    ("response limit: a small chunked response is read",
      match small with | .ok j => j == Json.str "small" | .error _ => false),
    ("response limit: a chunked response past the limit is refused", big matches .error _),
    ("response limit: and not read to its end", sent < server.total / 2),
    ("response limit: reading stops past the bound", bounded.isNone)]

/-- GitHub sign-in: the callback completes only a sign-in this browser started, i.e. one whose
    `state` comes back matching the cookie the login set. Every refusal happens before the code is
    exchanged, so none of these reach GitHub. -/
private def githubStateChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-github-state-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let ctx ← AppContext.create { dbPath := path, publicBaseUrl := "https://taxis.test",
                                githubClientId := some "gh-client", githubClientSecret := some "gh-secret" }
  let login ← runGet ctx ["auth", "github", "login"] [] none
  let state := match respHeader login "Location" with
    | some loc => (parseQuery ((loc.splitOn "?")[1]?.getD "")).lookup "state"
    | none => none
  let setCookie := respHeader login "Set-Cookie"
  let callback (query : List (String × String)) (cookie : Option String) :=
    runGet ctx ["auth", "github", "callback"] ([("code", "c0de")] ++ query) cookie
  let isBadRequest (r : Except ApiError ApiResponse) :=
    match r with | .error (.badRequest _) => true | _ => false
  let st := state.getD ""
  pure [
    ("github: login sends a random state", st.length == 64),
    ("github: login binds the state to this browser",
      (setCookie.any (·.startsWith "__Host-taxis_github=")) && cookieValue setCookie == state
        && setCookie.any (fun c => (c.splitOn "; ").contains "HttpOnly" && (c.splitOn "; ").contains "Secure")),
    ("github: the state cookie is cleared with the same name and attributes",
      let attrs (c : String) := ((c.splitOn "; ").drop 1).filter (!·.startsWith "Max-Age=")
      let set := githubStateCookie st true
      let clear := githubStateClearCookie true
      clear.startsWith "__Host-taxis_github=;" && attrs clear == attrs set
        && (clear.splitOn "; ").contains "Max-Age=0"),
    ("github: two logins get different states",
      (respHeader (← runGet ctx ["auth", "github", "login"] [] none) "Location") != respHeader login "Location"),
    ("github: a callback without state is refused",
      isBadRequest (← callback [] (some s!"__Host-taxis_github={st}"))),
    ("github: a callback without the browser's cookie is refused",
      isBadRequest (← callback [("state", st)] none)),
    ("github: a callback whose state is not this browser's is refused",
      isBadRequest (← callback [("state", st)] (some "__Host-taxis_github=0123"))),
    ("github: an empty state is refused",
      isBadRequest (← callback [("state", "")] (some "__Host-taxis_github=")))]

/-- A change made with the browser session must come from the tracker's own pages; reads, API
    tokens and requests that are not a browser's are unaffected. Requests go through
    `resolveActor` as the server's own are, so it is the cookie that authenticates them. -/
private def crossOriginChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-cross-origin-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let ctx ← AppContext.create { dbPath := path, publicBaseUrl := "https://taxis.test" }
  let a ← ctx.withDb (createActor · { email := "a@x.io", displayName := "A" })
  let session ← randomToken
  ctx.withDb (Db.createSession · session a.id sessionTtl)
  let pat := "issues_pat_crossorigin"
  let _ ← ctx.withDb (createToken · a.id "cli" (Crypto.sha256Hex pat) "issues_pat_c")
  let send (method : Std.Http.Method) (segments : List String) (hdrs : List (String × String))
      (body : String := "") : IO (Except ApiError ApiResponse) := do
    let req : Req := { method, segments, query := fun _ => none, body,
                       header := fun h => hdrs.lookup h }
    (dispatch ctx (← resolveActor ctx req)).run
  let cookie := ("cookie", s!"__Host-issues_session={session}")
  let create (hdrs : List (String × String)) :=
    send .post ["issues"] hdrs (Json.mkObj [("title", "t")]).compress
  let isOk (r : Except ApiError ApiResponse) := match r with | .ok _ => true | .error _ => false
  let isForbidden (r : Except ApiError ApiResponse) :=
    match r with | .error (.forbidden _) => true | _ => false
  pure [
    ("cross-origin: a same-origin write with the session is accepted",
      isOk (← create [cookie, ("sec-fetch-site", "same-origin")])),
    ("cross-origin: a cross-site write with the session is refused",
      isForbidden (← create [cookie, ("sec-fetch-site", "cross-site")])),
    ("cross-origin: a same-site (other origin) write with the session is refused",
      isForbidden (← create [cookie, ("sec-fetch-site", "same-site")])),
    ("cross-origin: without Sec-Fetch-Site, a foreign Origin is refused",
      isForbidden (← create [cookie, ("origin", "https://evil.test")])),
    ("cross-origin: without Sec-Fetch-Site, the tracker's own Origin is accepted",
      isOk (← create [cookie, ("origin", "https://taxis.test")])),
    ("cross-origin: without Sec-Fetch-Site, an opaque Origin (null) is refused",
      isForbidden (← create [cookie, ("origin", "null")])),
    ("cross-origin: a same-origin PATCH with the session is accepted",
      isOk (← send .patch ["issues", "1"] [cookie, ("sec-fetch-site", "same-origin"),
        ("origin", "https://taxis.test")] (Json.mkObj [("title", "t2")]).compress)),
    ("cross-origin: a cross-site delete with the session is refused",
      isForbidden (← send .delete ["issues", "1"] [cookie, ("sec-fetch-site", "cross-site")])),
    ("cross-origin: a request that is not a browser's is accepted",
      isOk (← create [cookie])),
    ("cross-origin: an API token is accepted from anywhere",
      isOk (← create [("authorization", s!"Bearer {pat}"), ("sec-fetch-site", "cross-site")])),
    ("cross-origin: reads with the session are unaffected",
      isOk (← send .get ["me"] [cookie, ("sec-fetch-site", "cross-site")]))]

/-- Starting sign-ins is limited per client at the handler: `429` for the one at its bound,
    business as usual for everyone else. -/
private def oidcLimitChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-oidc-limit-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let issuer := "https://op.test"
  let provider : OidcProvider := { name := "fake", label := "Fake", issuer, clientId := "taxis-client",
                                   clientSecret := some "s3cret" }
  let base ← AppContext.create { dbPath := path, publicBaseUrl := "https://taxis.test",
                                 oidcProviders := #[provider] }
  let fake : FakeProvider := { issuer, codes := ← IO.mkRef [], rotated := ← IO.mkRef false,
                               jwksFetches := ← IO.mkRef 0, issParam := ← IO.mkRef false }
  let ctx := { base with http := fake.http }
  let start (client : String) (accept : Option String := none) : IO (Except ApiError ApiResponse) := do
    let req : Req := { method := .get, segments := ["auth", "oidc", "fake", "login"],
                       query := fun _ => none, body := "", client := some client,
                       header := fun h => if h == "accept" then accept else none }
    (dispatch ctx req).run
  let mut busy := true
  for _ in [0:Db.maxPendingLoginsPerClient] do
    busy := busy && (respHeader (← start "198.51.100.7") "Location").isSome
  let limited ← start "198.51.100.7"
  let other ← start "198.51.100.8"
  let asJson ← start "198.51.100.9" (some "application/json")
  let limitedJson ← start "198.51.100.7" (some "application/json")
  let is429 (r : Except ApiError ApiResponse) := match r with
    | .error e => e.status == .tooManyRequests && e.toResponse.headers.contains ("Retry-After", "60")
        && mentions e.message "try again"
    | .ok _ => false
  pure [
    ("limit: a client's sign-ins start normally up to its bound", busy),
    ("limit: past it the client is answered 429, with Retry-After", is429 limited),
    ("limit: another client's sign-in still starts", (respHeader other "Location").isSome),
    ("limit: the sign-in screen gets the URL as JSON, and the cookie",
      match asJson with
      | .ok r => r.status == .ok && (r.body.getObjValAs? String "url").toOption.any
          (·.startsWith s!"{issuer}/authorize?") && (respHeader asJson "Set-Cookie").isSome
      | .error _ => false),
    ("limit: and the refusal as an error it can show", is429 limitedJson)]

/-- The whole sign-in, against `FakeProvider`: login redirect, callback, token exchange with PKCE
    and client authentication, ID token verification, session. -/
private def oidcEndToEndChecks : IO (List (String × Bool)) := do
  let path : System.FilePath := "/tmp/issues-oidc-e2e-test.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let issuer := "https://op.test"
  let provider : OidcProvider := { name := "fake", label := "Fake", issuer, clientId := "taxis-client",
                                   clientSecret := some "s3cret" }
  let down : OidcProvider := { name := "down", label := "Down", issuer := "https://down.test",
                               clientId := "taxis-client" }
  let base ← AppContext.create { dbPath := path, publicBaseUrl := "https://taxis.test",
                                 oidcProviders := #[provider, down], adminEmails := ["boss@op.test"] }
  let fake : FakeProvider := { issuer, codes := ← IO.mkRef [], rotated := ← IO.mkRef false,
                               jwksFetches := ← IO.mkRef 0, issParam := ← IO.mkRef false }
  let ctx := { base with http := fake.http }
  let now ← nowSeconds
  let claimsFor (nonce sub email : String) :=
    testClaims (iss := issuer) (aud := "taxis-client") (sub := sub) (exp := now + 300) (iat := now)
      (nonce := some nonce) (extra := [("email", Json.str email), ("email_verified", true), ("name", "Boss")])
  let callback (params : List (String × String)) (code : String) (cookie : Option String)
      (extra : List (String × String) := []) :=
    runGet ctx ["auth", "oidc", "fake", "callback"]
      ([("code", code), ("state", (params.lookup "state").getD "")] ++ extra) cookie
  let nonceOf (params : List (String × String)) := (params.lookup "nonce").getD ""
  let (login, params, binding) ← startLogin ctx none
  let mut out : List (String × Bool) := [
    ("login redirects to the authorization endpoint",
      (respHeader login "Location").any (·.startsWith s!"{issuer}/authorize?")),
    ("login asks for a code with PKCE S256",
      params.lookup "response_type" == some "code" && params.lookup "code_challenge_method" == some "S256"
        && (params.lookup "code_challenge").any (·.length == 43)),
    ("login sends client id, redirect URI, scopes, state and nonce",
      params.lookup "client_id" == some "taxis-client"
        && params.lookup "redirect_uri" == some "https://taxis.test/auth/oidc/fake/callback"
        && params.lookup "scope" == some "openid email profile"
        && (params.lookup "state").any (·.length == 64) && (nonceOf params).length == 64),
    ("login sets the browser-binding cookie, __Host- on https",
      (respHeader login "Set-Cookie").any (fun c => c.startsWith "__Host-taxis_oidc=" &&
        mentions c "; Path=/;" && mentions c "; Secure" && !mentions c "Domain")
        && binding.any (·.length == 64)),
    ("a sign-in does not ask the provider to sign in again", params.lookup "prompt" == none)]
  let ck (b : Option String) := b.map (s!"__Host-taxis_oidc={·}")
  let bindingCookie := ck binding
  fake.approve params "code-1" (claimsFor (nonceOf params) "boss-sub" "boss@op.test")
  let cb ← callback params "code-1" bindingCookie [("iss", issuer)]
  let signedIn ← match cookieValue (respHeader cb "Set-Cookie") with
    | some tok => ctx.withDb (Db.sessionActor · tok)
    | none => pure none
  out := out ++ [
    ("the callback signs in and redirects home",
      respHeader cb "Location" == some "/" && signedIn.any (·.email == "boss@op.test")),
    ("the new actor is named by the provider", signedIn.any (·.displayName == "Boss")),
    ("adminEmails bootstraps an administrator", signedIn.any (·.admin)),
    ("the identity is linked by (iss, sub)",
      ((← ctx.withDb (getIdentity · issuer "boss-sub")).map (·.actorId)) == signedIn.map (·.id))]
  -- The same callback again: the state is spent.
  out := out ++ [("a callback is good once", isUnauthorized (← callback params "code-1" bindingCookie))]
  -- Every sign-in gets a binding of its own, even in a browser that holds one; another browser
  -- cannot finish it.
  let (_, params2, binding2) ← startLogin ctx bindingCookie
  fake.approve params2 "code-2" (claimsFor (nonceOf params2) "boss-sub" "boss@op.test")
  let otherBrowser := some s!"__Host-taxis_oidc={String.ofList (List.replicate 64 'a')}"
  out := out ++ [
    ("a fresh binding cookie for every sign-in", binding2.isSome && binding2 != binding),
    ("a callback in another browser is refused", isUnauthorized (← callback params2 "code-2" otherBrowser)),
    ("a callback with the binding under its old name is refused",
      isUnauthorized (← callback params2 "code-2" (binding2.map (s!"taxis_oidc={·}"))))]
  -- A mix-up: the response says it came from another issuer.
  let (_, params3, b3) ← startLogin ctx bindingCookie
  fake.approve params3 "code-3" (claimsFor (nonceOf params3) "boss-sub" "boss@op.test")
  out := out ++ [("a response naming another issuer is refused",
    isUnauthorized (← callback params3 "code-3" (ck b3) [("iss", "https://evil.test")]))]
  -- A provider that says it names itself in responses (RFC 9207) must have.
  fake.issParam.set true
  ctx.oidcCache.modify fun m => m.insert "fake" { (m.getD "fake" {}) with discovery := none }
  let (_, params3b, b3b) ← startLogin ctx bindingCookie
  fake.approve params3b "code-3b" (claimsFor (nonceOf params3b) "boss-sub" "boss@op.test")
  let (_, params3c, b3c) ← startLogin ctx bindingCookie
  fake.approve params3c "code-3c" (claimsFor (nonceOf params3c) "boss-sub" "boss@op.test")
  out := out ++ [
    ("a response without iss is refused where the provider promises one",
      match ← callback params3b "code-3b" (ck b3b) with
      | .error (.unauthorized m) => mentions m "issuer" | _ => false),
    ("a response with the right iss is accepted there",
      respHeader (← callback params3c "code-3c" (ck b3c) [("iss", issuer)]) "Location" == some "/")]
  fake.issParam.set false
  ctx.oidcCache.modify fun m => m.insert "fake" { (m.getD "fake" {}) with discovery := none }
  -- An ID token for another sign-in's nonce.
  let (_, params4, b4) ← startLogin ctx bindingCookie
  fake.approve params4 "code-4" (claimsFor "not-this-one" "boss-sub" "boss@op.test")
  out := out ++ [("an ID token with another nonce is refused",
    match ← callback params4 "code-4" (ck b4) with
    | .error (.unauthorized m) => mentions m "nonce" | _ => false)]
  -- A wrong PKCE verifier: the provider refuses the code.
  let (_, params4b, b4b) ← startLogin ctx bindingCookie
  fake.approve (params4b.filter (·.1 != "code_challenge") ++ [("code_challenge", "x")]) "code-4b"
    (claimsFor (nonceOf params4b) "boss-sub" "boss@op.test")
  out := out ++ [("a code bound to another PKCE challenge is refused",
    isUnauthorized (← callback params4b "code-4b" (ck b4b)))]
  -- The provider rotates to a key taxis has not seen: fetched again, once, and accepted.
  fake.rotated.set true
  ctx.oidcCache.modify fun m => m.insert "fake" { (m.getD "fake" {}) with keysAt := now - 3600 }
  let fetchesBefore ← fake.jwksFetches.get
  let (_, params5, b5) ← startLogin ctx bindingCookie
  fake.approve params5 "code-5" (claimsFor (nonceOf params5) "new-sub" "new@op.test")
  let rotated ← callback params5 "code-5" (ck b5)
  out := out ++ [
    ("a rotated-in key is fetched and accepted", respHeader rotated "Location" == some "/"),
    ("the key set was fetched once for it", (← fake.jwksFetches.get) == fetchesBefore + 1),
    ("a non-admin email is not made admin",
      match ← ctx.withDb (getActorByEmail · "new@op.test") with | some a => !a.admin | none => false)]
  -- Linking: a POST from the tracker's own pages, by the browser session — never by an API token.
  let gh ← ctx.withDb (createActor · { email := "gh@op.test", displayName := "GH", githubId := some "7" })
  let ghSession ← randomToken
  ctx.withDb (Db.createSession · ghSession gh.id sessionTtl)
  let ghPat := "issues_pat_ghsecret"
  let _ ← ctx.withDb (createToken · gh.id "cli" (Crypto.sha256Hex ghPat) "issues_pat_g")
  let ghCookie := s!"__Host-issues_session={ghSession}"
  let sameSite := ("sec-fetch-site", "same-origin")
  -- As the server sees it: the actor resolved from the request's credentials first.
  let run (method : Std.Http.Method) (segments : List String) (hdrs : List (String × String))
      (query : List (String × String) := []) : IO (Except ApiError ApiResponse) := do
    let req ← resolveActor ctx { method, segments, query := (query.lookup ·), body := "",
                                 header := (hdrs.lookup ·) }
    (dispatch ctx req).run
  let startLink (hdrs : List (String × String)) := do
    let r ← run .post ["auth", "oidc", "fake", "link"] hdrs
    let params := match r with
      | .ok resp => match resp.body.getObjValAs? String "url" with
        | .ok u => parseQuery ((u.splitOn "?")[1]?.getD "")
        | .error _ => []
      | .error _ => []
    pure (r, params, cookieValue (respHeader r "Set-Cookie"))
  let withSession (session : String) (b : Option String) :=
    b.map (s!"__Host-issues_session={session}; __Host-taxis_oidc={·}")
  let (linkStart, params6, b6) ← startLink [("cookie", ghCookie), sameSite]
  fake.approve params6 "code-6" (claimsFor (nonceOf params6) "gh-pyle-sub" "someone@op.test")
  let linked ← callback params6 "code-6" (withSession ghSession b6)
  let refused (r : Except ApiError ApiResponse) := match r with | .error _ => true | .ok _ => false
  let isForbidden (r : Except ApiError ApiResponse) := match r with
    | .error (.forbidden _) => true | _ => false
  out := out ++ [
    ("linking answers the provider's URL",
      (params6.lookup "state").isSome && (respHeader linkStart "Set-Cookie").isSome),
    ("linking makes the provider ask the person to sign in again", params6.lookup "prompt" == some "login"),
    ("linking keeps the session",
      respHeader linked "Location" == some "/" && respHeader linked "Set-Cookie" == none),
    ("the identity is linked to the signed-in actor",
      ((← ctx.withDb (getIdentity · issuer "gh-pyle-sub")).map (·.actorId)) == some gh.id),
    ("a link started with a Bearer API token is refused",
      isUnauthorized (← run .post ["auth", "oidc", "fake", "link"]
        [("authorization", s!"Bearer {ghPat}"), sameSite])),
    ("… even from the tracker's own origin",
      isUnauthorized (← run .post ["auth", "oidc", "fake", "link"]
        [("authorization", s!"Bearer {ghPat}"), ("origin", "https://taxis.test")])),
    ("linking needs a session", isUnauthorized (← run .post ["auth", "oidc", "fake", "link"] [sameSite])),
    ("a link started from another site is refused",
      isForbidden (← run .post ["auth", "oidc", "fake", "link"]
        [("cookie", ghCookie), ("sec-fetch-site", "cross-site")])),
    ("a link with a foreign Origin is refused",
      isForbidden (← run .post ["auth", "oidc", "fake", "link"]
        [("cookie", ghCookie), ("origin", "https://evil.test")])),
    ("a link saying nothing of where it comes from is refused",
      isForbidden (← run .post ["auth", "oidc", "fake", "link"] [("cookie", ghCookie)])),
    ("a link from the tracker's Origin is accepted",
      !refused (← run .post ["auth", "oidc", "fake", "link"]
        [("cookie", ghCookie), ("origin", "https://taxis.test")])),
    ("GET login?link=1 links nothing",
      match ← run .get ["auth", "oidc", "fake", "login"] [("cookie", ghCookie)] [("link", "1")] with
      | .error (.badRequest _) => true | _ => false)]
  -- The callback of a link is honoured only while the browser is still signed in as that actor.
  let bossSession := (cookieValue (respHeader cb "Set-Cookie")).getD ""
  let (_, params7, b7) ← startLink [("cookie", ghCookie), sameSite]
  fake.approve params7 "code-7" (claimsFor (nonceOf params7) "gh-second-sub" "x@op.test")
  let (_, params8, b8) ← startLink [("cookie", ghCookie), sameSite]
  fake.approve params8 "code-8" (claimsFor (nonceOf params8) "gh-second-sub" "x@op.test")
  out := out ++ [
    ("a link's callback without the session is refused", isUnauthorized (← callback params7 "code-7" (ck b7))),
    ("a link's callback signed in as someone else is refused",
      isUnauthorized (← callback params8 "code-8" (withSession bossSession b8))),
    ("and links nothing", (← ctx.withDb (getIdentity · issuer "gh-second-sub")).isNone)]
  -- An actor sees their own identities, and may unlink them; no one else may.
  let mine (session : String) := do
    match ← run .get ["me", "identities"] [("cookie", s!"__Host-issues_session={session}")] with
    | .ok r => pure r.body.compress
    | .error _ => pure ""
  let ghIds ← mine ghSession
  let unlink (session : String) := run .delete ["me", "identities"]
    [("cookie", s!"__Host-issues_session={session}")] [("issuer", issuer), ("subject", "gh-pyle-sub")]
  let byOther ← unlink bossSession
  let byOwner ← unlink ghSession
  out := out ++ [
    ("an actor lists their own identities, issuer and subject included",
      mentions ghIds "gh-pyle-sub" && mentions ghIds issuer),
    ("and no one else's", !mentions (← mine bossSession) "gh-pyle-sub"),
    ("listing needs a sign-in", isUnauthorized (← run .get ["me", "identities"] [])),
    ("another actor cannot unlink it", match byOther with | .error (.notFound _) => true | _ => false),
    ("the actor can", !refused byOwner && (← ctx.withDb (getIdentity · issuer "gh-pyle-sub")).isNone)]
  -- A provider that cannot be reached: nothing recorded, and not asked again at once.
  let calls ← IO.mkRef 0
  let ctxCounted := { ctx with http := fun m u h b => do calls.modify (· + 1); fake.http m u h b }
  let downLogin := do
    let r ← (dispatch ctxCounted { method := .get, segments := ["auth", "oidc", "down", "login"],
                                   query := fun _ => none, body := "" }).run
    pure (match r with | .error (.server _) => true | _ => false)
  let firstDown ← downLogin
  let secondDown ← downLogin
  let pendingDown ← ctx.withDb fun db => do
    (← db query!"SELECT COUNT(*) FROM oidc_logins WHERE provider = 'down'" as Int64).toArray
  out := out ++ [
    ("a provider whose discovery fails is a server error", firstDown && secondDown),
    ("its failure is remembered rather than asked again", (← calls.get) == 1),
    ("and no sign-in is recorded for it", pendingDown == #[0]),
    ("an unknown provider is a 404",
      match ← runGet ctx ["auth", "oidc", "nope", "login"] [] none with
      | .error (.notFound _) => true | _ => false),
    ("an error from the provider is reported",
      match ← runGet ctx ["auth", "oidc", "fake", "callback"] [("error", "access_denied")] none with
      | .error (.unauthorized m) => mentions m "access_denied" | _ => false)]
  -- Token-based API access is untouched: a personal access token still authenticates.
  let boss := signedIn.get!
  let secret := "issues_pat_testsecret"
  let _ ← ctx.withDb (createToken · boss.id "cli" (Crypto.sha256Hex secret) "issues_pat_t")
  let patReq : Req := {
    method := .get
    segments := ["me"]
    query := fun _ => none
    body := ""
    header := fun h => if h == "authorization" then some s!"Bearer {secret}" else none }
  let viaPat ← resolveActor ctx patReq
  out := out ++ [("a personal access token still authenticates", viaPat.actor.map (·.id) == some boss.id)]
  -- `/session` lists the provider by label, and nothing of its configuration.
  let sessText := match ← runGet ctx ["session"] [] none with | .ok r => r.body.compress | .error _ => ""
  out := out ++ [
    ("/session lists the providers",
      mentions sessText "\"label\":\"Fake\"" && mentions sessText "/auth/oidc/fake/login"),
    ("/session does not leak the client configuration",
      !mentions sessText "taxis-client" && !mentions sessText "s3cret"),
    ("/session offers no password sign-in", !mentions sessText "centralPassword")]
  let pwReq : Req := { method := .post, segments := ["auth", "password-login"],
                       query := fun _ => none, body := "{\"email\":\"a@x.io\",\"password\":\"p\"}" }
  let pwLogin ← (dispatch ctx pwReq).run
  out := out ++ [("there is no password sign-in route", pwLogin matches .error (.notFound _))]
  pure out

set_option maxRecDepth 4000 in
def main : IO Unit := do
  let failures ← IO.mkRef 0
  let check (name : String) (cond : Bool) : IO Unit := do
    if cond then IO.println s!"  ok  {name}"
    else IO.println s!"  FAIL {name}"; failures.modify (· + 1)

  IO.println "JSON round-trips"
  check "actor" (roundtrips ({ id := ⟨1⟩, email := "a@x", displayName := "A", groups := #[⟨2⟩] } : Actor))
  check "actor bot" (roundtrips ({ id := ⟨1⟩, email := "b@x", displayName := "Bot", bot := true } : Actor))
  check "group" (roundtrips ({ id := ⟨1⟩, name := "g", description := some "d" } : Group))
  check "issue-state open" (roundtrips IssueState.open)
  check "issue-state completed" (roundtrips IssueState.completed)
  check "check-status" (roundtrips CheckStatus.passing)
  check "id-as-number" ((toJson (ActorId.mk 7)).compress == "7")
  check "state-as-string" ((toJson IssueState.closed).compress == "\"closed\"")

  IO.println "Database layer"
  let path : System.FilePath := "/tmp/issues-selftest.sqlite"
  for suffix in ["", "-wal", "-shm"] do
    try IO.FS.removeFile (path.toString ++ suffix) catch _ => pure ()
  let db ← connect path
  migrate db

  let g ← createGroup db { name := "core" }
  check "group created" (g.name == "core")
  let a ← createActor db { email := "a@x.io", displayName := "Alice", groups := #[g.id] }
  check "actor has group" (a.groups == #[g.id])
  check "actor lookup by email" ((← getActorByEmail db "a@x.io").isSome)
  check "actor not admin by default" (a.admin == false)
  setActorAdmin db a.id true
  check "actor admin set" (((← getActor db a.id).map (·.admin)) == some true)
  let botActor ← createActor db { email := "bot@x.io", displayName := "CI Bot", bot := true }
  check "actor bot flag stored" (botActor.bot == true)
  check "actor bot default false" (a.bot == false)

  let bug ← createLabel db { name := "bug", description := some "a defect", color := some "#e11d48" }
  check "label created" (bug.name == "bug")
  check "label color stored" (bug.color == "#e11d48")
  check "label default color" ((← createLabel db { name := "chore" }).color == "#6b7280")
  let parent ← createIssue db { title := "Parent" }
  let dep ← createIssue db { title := "Dependency" }
  let child ← createIssue db { title := "Child", goal := "the child ships", parent := some parent.id, dependencies := #[dep.id], assignees := #[a.id], labels := #[bug.id] }
  check "child has parent" (child.parent == some parent.id)
  check "child has goal" (child.goal == "the child ships")
  check "child has dependency" (child.dependencies == #[dep.id])
  check "child has assignee" (child.assignees == #[a.id])
  check "child has label" (child.labels == #[bug.id])
  check "dependency edge recorded" ((← allDependencyEdges db).any (fun (i, d) => i.val == child.id.val && d.val == dep.id.val))
  check "label lookup by name" ((← getOrCreateLabelByName db "bug") == bug.id)

  -- locking
  let _ ← updateIssue db child.id { locked := some true }
  check "issue locked" (((← getIssue db child.id).map (·.locked)) == some true)
  let lockTitle ←
    try let _ ← updateIssue db child.id { title := some "renamed" }; pure false
    catch e => pure ((validationMessage? e).isSome)
  check "locked title change rejected" lockTitle
  let lockGoal ←
    try let _ ← updateIssue db child.id { goal := some "something else" }; pure false
    catch e => pure ((validationMessage? e).isSome)
  check "locked goal change rejected" lockGoal
  let lockAssignee ←
    try let _ ← updateIssue db child.id { assignees := some #[] }; pure true
    catch _ => pure false
  check "locked allows assignee change" lockAssignee
  let _ ← updateIssue db child.id { locked := some false }

  -- parent cycle detection (child's parent is `parent`; making `parent`'s parent `child` cycles)
  let cyclic ←
    try let _ ← updateIssue db parent.id { parent := some (some child.id) }; pure false
    catch _ => pure true
  check "parent cycle rejected" cyclic

  -- clearing the parent via an explicit null
  let _ ← updateIssue db child.id { parent := some none }
  check "parent cleared" (((← getIssue db child.id).bind (·.parent)).isNone)
  let _ ← updateIssue db child.id { parent := some (some parent.id) }

  -- search + filter
  let found ← listIssues db none none none (some "Child") none
  check "search finds child" (found.any (·.title == "Child"))
  let openOnly ← listIssues db none (some .open) none none none
  check "state filter" (openOnly.size == 3)

  -- artifacts + checks
  let art ← createArtifact db child.id { kind := "github-branch", payload := Json.mkObj [("owner", "o"), ("repo", "r"), ("branch", "main")] }
  check "artifact attached" (art.kind == "github-branch")
  let chk ← createCheck db child.id { kind := "github-ci" }
  check "check pending" (chk.status == .pending)
  recordCheckResult db chk.id .passing (some "ok")
  check "check result recorded" (((← getCheck db chk.id).map (·.status)) == some .passing)

  -- comments
  let cmt ← createComment db child.id (some a.id) { body := "first comment" }
  check "comment created" (cmt.body == "first comment")
  check "comment author name" (cmt.authorName == some "Alice")
  let _ ← createComment db child.id none { body := "system note" }
  check "comments listed oldest-first" ((← issueComments db child.id).size == 2)
  let _ ← updateComment db cmt.id "first comment (edited)"
  check "comment edited" (((← getComment db cmt.id).map (·.body)) == some "first comment (edited)")
  check "comment deleted" (← deleteComment db cmt.id)
  check "one comment remains" ((← issueComments db child.id).size == 1)

  -- events / history
  let _ ← updateIssue db child.id { title := some "Child renamed" } (some a.id)
  let evs ← issueEvents db child.id
  check "title change recorded" (evs.any (·.kind == "title"))
  check "event attributed to actor" (evs.any (fun e => e.kind == "title" && (e.actorId.map (·.val)) == some a.id.val))
  check "event has actor name" (evs.any (fun e => e.kind == "title" && e.actorName == some "Alice"))
  let _ ← updateIssue db child.id { goal := some "the child ships on time" } (some a.id)
  check "goal change recorded" ((← issueEvents db child.id).any (·.kind == "goal"))
  let _ ← updateIssue db child.id { state := some .completed } (some a.id)
  check "state change recorded" ((← issueEvents db child.id).any (·.kind == "state"))
  let _ ← updateIssue db child.id { assignees := some #[a.id] } (some a.id)
  check "assignee change recorded" ((← issueEvents db child.id).any (·.kind == "assignees"))
  recordEvent db child.id (some a.id) "check_added" (Json.mkObj [("kind", "github-ci")])
  check "manual event recorded" ((← issueEvents db child.id).any (·.kind == "check_added"))

  -- api tokens
  let secret := "issues_pat_deadbeef"
  let tok ← createToken db a.id "ci-bot" (Crypto.sha256Hex secret) "issues_pat_dead"
  check "token created" (tok.name == "ci-bot")
  check "token resolves actor" (((← actorForTokenHash db (Crypto.sha256Hex secret)).map (·.id)) == some a.id)
  check "wrong token hash resolves nobody" ((← actorForTokenHash db (Crypto.sha256Hex "nope")).isNone)
  check "token delete scoped to owner" (!(← deleteToken db tok.id ⟨999⟩))
  check "token deleted by owner" (← deleteToken db tok.id a.id)

  -- delete cascade
  check "delete issue" (← deleteIssue db child.id)
  check "artifacts gone after cascade" ((← issueArtifacts db child.id).isEmpty)
  check "comments gone after cascade" ((← issueComments db child.id).isEmpty)

  IO.println "SHA-256"
  -- NIST test vectors.
  check "sha256 empty" (Crypto.sha256Hex "" == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  check "sha256 abc" (Crypto.sha256Hex "abc" == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check "sha256 long"
    (Crypto.sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
      == "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")

  IO.println "Plugin registry"
  check "github-branch registered" ((← Plugins.artifactHandler? "github-branch").isSome)
  check "github-ci registered" ((← Plugins.checkHandler? "github-ci").isSome)
  check "json-endpoint registered" ((← Plugins.checkHandler? "json-endpoint").isSome)
  check "unknown kind absent" ((← Plugins.artifactHandler? "nope").isNone)
  -- A check's endpoint is a URL the user typed: only `http` and `https` are fetched, and the
  -- contents of a local file never come back as the check's detail.
  let userCfg := Http.curlConfig "GET" "http://status.example/x" (limits := Http.Limits.userUrl)
  check "check URL: http and https only, on redirects too"
    ((userCfg.splitOn "\n").contains "proto = \"=http,https\""
      && (userCfg.splitOn "\n").contains "proto-redir = \"=http,https\"")
  check "check URL: bounded in time and size"
    ((userCfg.splitOn "\n").contains "max-time = \"10\""
      && (userCfg.splitOn "\n").contains "max-filesize = \"1048576\"")
  let localFile : System.FilePath := "/tmp/issues-selftest-check-file.json"
  IO.FS.writeFile localFile "{\"secret\": \"local-file-contents\"}"
  let (fileStatus, fileDetail) ← Plugins.jsonEndpointEvaluate db
    (Json.mkObj [("url", Json.str s!"file://{localFile}"), ("path", "secret"), ("op", "exists")])
    child #[]
  check "check URL: file:// is not fetched"
    (fileStatus == .error && !((fileDetail.getD "").splitOn "local-file-contents").length > 1)
  match ← Plugins.artifactHandler? "github-branch" with
  | some h =>
    check "valid payload accepted" ((← h.validate (Json.mkObj [("owner", "o"), ("repo", "r"), ("branch", "b")])) |>.toOption |>.isSome)
    check "invalid payload rejected" ((← h.validate (Json.mkObj [("owner", "o")])) |>.toOption |>.isNone)
  | none => check "handler present" false

  IO.println "Context artifacts"
  -- Both payload fields are required, and the label is the title rather than anything guessed out
  -- of the text — which leaves shortening as the only thing the server derives from a payload it
  -- otherwise stores verbatim.
  check "context label is the title" (Plugins.contextLabel "Repro steps" == "Repro steps")
  check "context label is trimmed" (Plugins.contextLabel "  Repro steps \n" == "Repro steps")
  check "context label of an empty title" (Plugins.contextLabel "   " == "context")
  check "context label truncates" ((Plugins.truncateTo (String.ofList (List.replicate 90 'x')) 60).endsWith "…")
  check "context label leaves short text alone" (Plugins.truncateTo "short" 60 == "short")
  match ← Plugins.artifactHandler? "context" with
  | some h =>
    check "context payload requires text" ((← h.validate (Json.mkObj [("title", "t")])) |>.toOption |>.isNone)
    check "context payload requires title" ((← h.validate (Json.mkObj [("text", "note")])) |>.toOption |>.isNone)
    check "context payload rejects whitespace-only text"
      ((← h.validate (Json.mkObj [("title", "t"), ("text", " \n ")])) |>.toOption |>.isNone)
    check "context payload rejects whitespace-only title"
      ((← h.validate (Json.mkObj [("title", " "), ("text", "note")])) |>.toOption |>.isNone)
    -- A wrong-typed field is told apart from an absent one: a bot writing this payload by hand is
    -- the stated audience, and "missing" would send it looking in the wrong place.
    check "context payload rejects a non-string text"
      (match ← h.validate (Json.mkObj [("title", "t"), ("text", (42 : Nat))]) with
       | .error e => e == "'text' must be a string, but is 42"
       | .ok _ => false)
    check "context payload accepted"
      ((← h.validate (Json.mkObj [("title", "Repro steps"), ("text", "note")])) |>.toOption |>.isSome)
    -- Nothing to link to: a context artifact *is* its text, and the frontend renders the payload
    -- it already has. A url here would be a promise the kind cannot keep.
    let display ← h.render (Json.mkObj [("title", "Build environment"), ("text", "# Notes\nbody")])
    check "context renders its title and no link"
      (display.url.isNone && display.label == "Build environment")
  | none => check "context handler present" false

  IO.println "HMAC-SHA256"
  -- RFC 4231 test cases 1, 2, and 6 (the last exercising the hash-down of an over-long key).
  let bytes (b : UInt8) (n : Nat) : ByteArray := ⟨Array.replicate n b⟩
  check "hmac rfc4231 case 1"
    (Crypto.toHex (Crypto.hmac (bytes 0x0b 20) "Hi There")
      == "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7")
  check "hmac rfc4231 case 2"
    (Crypto.hmacHex "Jefe".toUTF8 "what do ya want for nothing?"
      == "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843")
  check "hmac rfc4231 case 6 (long key)"
    (Crypto.hmacHex (bytes 0xaa 131) "Test Using Larger Than Block-Size Key - Hash Key First"
      == "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54")

  IO.println "SigV4 presigning"
  -- The worked example from "Authenticating Requests: Using Query Parameters" in the S3 docs:
  -- a GET of test.txt in examplebucket, signed 2013-05-24 with the documented example keys.
  let awsExample : Taxis.Sigv4.Request := {
    method := "GET", host := "examplebucket.s3.amazonaws.com", path := "/test.txt"
    accessKey := "AKIAIOSFODNN7EXAMPLE", secretKey := "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"
    region := "us-east-1", amzDate := "20130524T000000Z", dateStamp := "20130524"
    expiresSeconds := 86400, headers := #[("host", "examplebucket.s3.amazonaws.com")] }
  check "sigv4 canonical request hash matches the AWS docs example"
    (Crypto.sha256Hex awsExample.canonicalRequest
      == "3bfa292879f6447bbcda7001decf97f4a54dc650c8942174ae0a9121cf58ad04")
  check "sigv4 signature matches the AWS docs example"
    (awsExample.signature == "aeeed9bbccd4d02ee5c0109b86d86835f995330da4c265957d157751f604d404")
  check "sigv4 url carries the signature"
    (awsExample.url.endsWith s!"&X-Amz-Signature={awsExample.signature}")
  check "uri-encode keeps unreserved" (Taxis.Sigv4.uriEncode "AZaz09-._~" == "AZaz09-._~")
  check "uri-encode escapes specials" (Taxis.Sigv4.uriEncode "a b/c" == "a%20b%2Fc")
  check "uri-encode can keep path slashes" (Taxis.Sigv4.uriEncode "a b/c" (keepSlash := true) == "a%20b/c")
  check "uri-encode is utf-8 per byte" (Taxis.Sigv4.uriEncode "é" == "%C3%A9")
  -- Header values are canonicalised per the spec's Trimall rule; signing the raw value would
  -- guarantee a mismatch with what the store's verifier reconstructs.
  check "canonical headers are trimmed" (Taxis.Sigv4.trimall "  image/png " == "image/png")
  check "canonical headers collapse inner whitespace"
    (Taxis.Sigv4.trimall "text/plain;\t charset=utf-8" == "text/plain; charset=utf-8")
  check "trimmed header value signs like its clean form"
    (({ awsExample with headers := #[("host", " examplebucket.s3.amazonaws.com ")] } : Taxis.Sigv4.Request).signature
      == awsExample.signature)
  check "amz timestamp epoch" (Plugins.amzTimestamp 0 == ("19700101T000000Z", "19700101"))
  check "amz timestamp leap day" (Plugins.amzTimestamp 951782400 == ("20000229T000000Z", "20000229"))
  check "amz timestamp recent" (Plugins.amzTimestamp 1735689600 == ("20250101T000000Z", "20250101"))
  check "amz timestamp mid-day" (Plugins.amzTimestamp (1735689600 + 3661) == ("20250101T010101Z", "20250101"))

  IO.println "File stores"
  -- Stores are configured from JSON, whichever notation the operator wrote them in: this is the
  -- `ISSUES_FILESTORES` spelling, and the `[[filestores]]` one is exercised under "Configuration".
  let storeConfig (s : String) : Json := (Json.parse s).toOption.getD Json.null
  check "filename passes through clean" (Plugins.sanitizeFilename "report_v2.pdf" == "report_v2.pdf")
  check "filename spaces and slashes flattened" (Plugins.sanitizeFilename "my report/2026.pdf" == "my-report-2026.pdf")
  check "filename of only separators refused" (Plugins.sanitizeFilename ".." == "file")
  check "size formatting bytes" (Plugins.humanSize 512 == "512 B")
  check "size formatting mb" (Plugins.humanSize (3 * 1024 * 1024 + 512 * 1024) == "3.5 MB")
  match ← Plugins.artifactHandler? "file" with
  | some h =>
    check "file payload requires store" ((← h.validate (Json.mkObj [("key", "k")])) |>.toOption |>.isNone)
    check "file payload requires key" ((← h.validate (Json.mkObj [("store", "s")])) |>.toOption |>.isNone)
    check "file payload rejects traversal keys"
      ((← h.validate (Json.mkObj [("store", "s"), ("key", "a/../b")])) |>.toOption |>.isNone)
    -- An unconfigured store is *not* a validation failure (it would make artifacts uneditable
    -- after a store rename); it degrades in the rendered display instead.
    check "file payload tolerates unconfigured store"
      ((← h.validate (Json.mkObj [("store", "nope"), ("key", "k")])) |>.toOption |>.isSome)
    let fileIssue ← createIssue db { title := "files" }
    let unknownStore ← h.renderOn db fileIssue.id (Json.mkObj [("store", "nope"), ("key", "k")])
    check "unknown store degrades in display"
      (unknownStore.url.isNone && unknownStore.label == "k — store 'nope' not configured")
    -- Configure a store, at which point the same payload becomes valid and renders to a link.
    let cfgErrors ← Plugins.configureFileStores (storeConfig
      "[{\"name\": \"test\", \"kind\": \"s3\", \"endpoint\": \"https://garage.example.com\", \"region\": \"garage\", \"bucket\": \"taxis\", \"accessKey\": \"GK1\", \"secretKey\": \"sk\", \"prefix\": \"taxis/\"}]")
    check "store configuration accepted" cfgErrors.isEmpty
    check "store lookup by name" ((← Plugins.fileStore? "test").isSome)
    check "file payload accepted with configured store"
      ((← h.validate (Json.mkObj [("store", "test"), ("key", "uploads/a.png")])) |>.toOption |>.isSome)
    let aPng := Json.mkObj [("store", "test"), ("key", "uploads/a.png"), ("name", "a.png"), ("size", (2048 : Nat))]
    -- A link is only signed for a key this server issued, on the issue it was issued for.
    check "file renders no link for a key the server did not issue"
      ((← h.renderOn db fileIssue.id aPng).url.isNone)
    recordFileUpload db "test" "uploads/a.png" none (some fileIssue.id)
    check "file renders no link without its issue" ((← h.render aPng).url.isNone)
    check "file renders no link on another issue" ((← h.renderOn db parent.id aPng).url.isNone)
    let display ← h.renderOn db fileIssue.id aPng
    check "file renders name and size" (display.label == "a.png (2.0 KB)")
    check "file renders a signed link under the store prefix"
      (display.url.any fun url =>
        url.startsWith "https://garage.example.com/taxis/taxis/uploads/a.png?"
          && (url.splitOn "X-Amz-Signature=").length == 2)
    match ← Plugins.fileStore? "test" with
    | some store =>
      match ← store.uploadUrl "uploads/b.png" "image/png" with
      | .ok (url, headers) =>
        check "upload url is a signed PUT target"
          (url.startsWith "https://garage.example.com/taxis/taxis/uploads/b.png?"
            && (url.splitOn "X-Amz-SignedHeaders=content-type%3Bhost").length == 2
            && headers == #[("Content-Type", "image/png")])
      | .error _ => check "upload url minted" false
    | none => check "store present for upload" false
  | none => check "file handler present" false
  -- Expiry policy, read back out of the minted URL: clamped to AWS's one-week ceiling, and a
  -- short TTL gets a rounding window no larger than itself rather than the default hour.
  let s3cfg (ttl : Nat) : Plugins.S3Config :=
    match Plugins.S3Config.parse (Json.mkObj [("endpoint", "https://s3.example.com"), ("region", "r"),
        ("bucket", "b"), ("accessKey", "ak"), ("secretKey", "sk"), ("urlTtlSeconds", toJson ttl)]) with
    | .ok c => c
    | .error _ => panic! "s3 config did not parse"
  check "expiry clamped to the aws week ceiling"
    (((← (s3cfg 604800).downloadUrl "k").splitOn "X-Amz-Expires=604800&").length == 2)
  check "short ttl keeps a short window"
    (((← (s3cfg 300).downloadUrl "k").splitOn "X-Amz-Expires=600&").length == 2)
  check "mistyped optional field rejected"
    ((Plugins.S3Config.parse (Json.mkObj [("endpoint", "https://h"), ("region", "r"), ("bucket", "b"),
        ("accessKey", "ak"), ("secretKey", "sk"), ("pathStyle", "false")])) matches .error _)
  check "file stores that are not a list reported"
    (!(← Plugins.configureFileStores (Json.str "not a list")).isEmpty)
  check "unknown backend kind reported"
    ((← Plugins.configureFileStores (storeConfig "[{\"name\": \"x\", \"kind\": \"nope\"}]")).any (·.startsWith "file store 'x'"))
  check "duplicate store name reported"
    ((← Plugins.configureFileStores (storeConfig "[{\"name\": \"test\", \"kind\": \"s3\"}]")).any (· == "duplicate file store name 'test'"))
  check "missing s3 field reported"
    ((← Plugins.configureFileStores (storeConfig
      "[{\"name\": \"y\", \"kind\": \"s3\", \"endpoint\": \"https://h\"}]")).any
        (fun e => e.startsWith "file store 'y'"))

  IO.println "Repository references"
  let canonical (u : String) := (Repo.RepoRef.parse? u).map (·.canonical)
  check "repo https url" (canonical "https://github.com/Owner/Repo" == some "github.com/owner/repo")
  check "repo .git suffix" (canonical "https://github.com/Owner/Repo.git" == some "github.com/owner/repo")
  check "repo scp form" (canonical "git@github.com:owner/repo.git" == some "github.com/owner/repo")
  check "repo bare owner/name" (canonical "owner/repo" == some "github.com/owner/repo")
  check "repo trailing slash" (canonical "https://github.com/owner/repo/" == some "github.com/owner/repo")
  check "repo non-github host" (canonical "https://gitlab.com/g/p" == some "gitlab.com/g/p")
  check "repo branch from tree url" ((Repo.RepoRef.parse? "https://github.com/o/r/tree/dev").bind (·.ref) == some "dev")
  check "repo short name" ((Repo.RepoRef.parse? "https://github.com/O/R").map (·.shortName) == some "O/R")
  check "repo empty rejected" (canonical "" == none)
  check "repo owner-only rejected" (canonical "https://github.com/owner" == none)

  IO.println "Lake dependency provider"
  let ghRef := (Repo.RepoRef.parse? "https://github.com/o/r").get!
  let reader (files : List (String × String)) : Plugins.RepoFileReader := fun path =>
    pure (.ok (files.lookup path))
  let manifest := "{\"packages\": [
    {\"url\": \"https://github.com/leanprover/leansqlite\", \"inherited\": false, \"inputRev\": \"v4.31.0\"},
    {\"url\": \"https://github.com/other/transitive\", \"inherited\": true}]}"
  match ← Plugins.lakeDeps ghRef (reader [("lake-manifest.json", manifest)]) with
  | .ok (some ds) =>
    check "manifest keeps direct dep" (ds.size == 1 && ds[0]!.target == "github.com/leanprover/leansqlite")
    check "manifest keeps pinned rev" (ds[0]!.detail == some "v4.31.0")
  | _ => check "manifest parsed" false
  let toml := "name = \"taxis\"\n\n[[require]]\nname = \"leansqlite\"\ngit = \"https://github.com/leanprover/leansqlite\"\nrev = \"v4.31.0\"\n\n[[lean_lib]]\nname = \"Taxis\"\n"
  match ← Plugins.lakeDeps ghRef (reader [("lakefile.toml", toml)]) with
  | .ok (some ds) =>
    check "toml require parsed" (ds.size == 1 && ds[0]!.target == "github.com/leanprover/leansqlite")
    check "toml rev parsed" (ds[0]!.detail == some "v4.31.0")
  | _ => check "toml parsed" false
  let lakefile := "import Lake\nrequire leansqlite from git \"https://github.com/leanprover/leansqlite\" @ \"v4.31.0\"\n"
  match ← Plugins.lakeDeps ghRef (reader [("lakefile.lean", lakefile)]) with
  | .ok (some ds) =>
    check "lakefile.lean require parsed" (ds.size == 1 && ds[0]!.target == "github.com/leanprover/leansqlite")
    check "lakefile.lean rev parsed" (ds[0]!.detail == some "v4.31.0")
  | _ => check "lakefile.lean parsed" false
  -- No manifest of any kind: not a Lake package, so the provider declines rather than claiming
  -- the repository with an empty dependency set.
  check "non-lake repo declined" ((← Plugins.lakeDeps ghRef (reader [("README.md", "hi")])) matches .ok none)
  check "lake provider registered" ((← Plugins.repoDepsProvider? "lake").isSome)
  check "github forge registered" ((← Plugins.repoForgeFor? "GitHub.com").isSome)
  check "unknown forge absent" ((← Plugins.repoForgeFor? "example.invalid").isNone)

  IO.println "Repository graph"
  let repoArtifact (url : String) : Artifact :=
    { id := ⟨0⟩, kind := "repository", payload := Json.mkObj [("url", url)] }
  let collected := Repo.collect #[
    (⟨1⟩, repoArtifact "https://github.com/Owner/Repo.git"),
    (⟨2⟩, repoArtifact "git@github.com:owner/repo"),
    (⟨1⟩, repoArtifact "not a url at all")]
  check "same repo written differently is one node" (collected.size == 1)
  check "node lists every issue it hangs off" (collected[0]!.issues == #[⟨1⟩, ⟨2⟩])
  check "unparseable repository artifact dropped" (collected.all (·.ref.canonical != "not a url at all"))

  IO.println "The repository an issue is about"
  -- Which artifact kinds name a repository is the plugins' business, not this module's: each
  -- answers for its own payload, so a kind added later joins in without anything here changing.
  let repoOf (kind : String) (payload : Json) : IO (Option String) := do
    let ref ← Repo.artifactRepo? { id := ⟨0⟩, kind, payload }
    pure (ref.map (·.canonical))
  let refOf (kind : String) (payload : Json) : IO (Option String) := do
    let ref ← Repo.artifactRepo? { id := ⟨0⟩, kind, payload }
    pure (ref.bind (·.ref))
  check "a repository artifact names its repository"
    ((← repoOf "repository" (Json.mkObj [("url", "https://github.com/Owner/Repo.git")]))
      == some "github.com/owner/repo")
  check "a pull request names the repository it is against"
    ((← repoOf "github-pr" (Json.mkObj [("url", "https://github.com/o/r/pull/12")]))
      == some "github.com/o/r")
  check "a branch names its repository"
    ((← repoOf "github-branch" (Json.mkObj [("owner", "o"), ("repo", "r"), ("branch", "dev")]))
      == some "github.com/o/r")
  check "a branch carries its branch as the ref"
    ((← refOf "github-branch" (Json.mkObj [("owner", "o"), ("repo", "r"), ("branch", "dev")]))
      == some "dev")
  check "a source location names its repository"
    ((← repoOf "source" (Json.mkObj [("repo", "o/r"), ("file", "Main.lean")]))
      == some "github.com/o/r")
  -- An explicit `ref` wins over one read out of the URL, the same way the dependency graph reads it.
  check "an explicit ref overrides the url's"
    ((← refOf "repository"
        (Json.mkObj [("url", "https://github.com/o/r/tree/main"), ("ref", "dev")])) == some "dev")
  check "a kind with nothing to do with repositories names none"
    ((← repoOf "context" (Json.mkObj [("title", "t"), ("text", "note")])).isNone)
  check "an unparseable payload names none"
    ((← repoOf "repository" (Json.mkObj [("url", "nonsense")])).isNone)

  -- The chain: a repository is attached once, to the issue standing for the project, and
  -- everything filed under it inherits it without repeating the attachment.
  let project ← createIssue db { title := "The project" }
  let epic ← createIssue db { title := "An epic", parent := some project.id }
  let task ← createIssue db { title := "A task", parent := some epic.id }
  let orphan ← createIssue db { title := "Filed under nothing" }
  let _ ← createArtifact db project.id
    { kind := "repository", payload := Json.mkObj [("url", "https://github.com/leanprover/lean4")] }
  let repoOfIssue (id : IssueId) (groups : Option (Array GroupId) := none) : IO (Option String) := do
    pure ((← Repo.issueRepo? db id groups).map (·.canonical))
  check "an issue's own repository" ((← repoOfIssue project.id) == some "github.com/leanprover/lean4")
  check "a child inherits it" ((← repoOfIssue epic.id) == some "github.com/leanprover/lean4")
  check "a grandchild inherits it too" ((← repoOfIssue task.id) == some "github.com/leanprover/lean4")
  check "an issue with nothing above it has none" ((← repoOfIssue orphan.id).isNone)
  -- The nearest attachment wins: a task against a different repository says so, rather than being
  -- overruled by the project it happens to be filed under.
  let _ ← createArtifact db task.id
    { kind := "github-pr", payload := Json.mkObj [("url", "https://github.com/leanprover/std4/pull/9")] }
  check "the nearest repository wins" ((← repoOfIssue task.id) == some "github.com/leanprover/std4")
  check "and does not disturb its siblings" ((← repoOfIssue epic.id) == some "github.com/leanprover/lean4")

  -- A repository is never inherited through an ancestor whose existence is hidden from the reader:
  -- the answer would otherwise disclose what the breadcrumb trail deliberately does not.
  let secret ← createIssue db { title := "Restricted project", visibility := #[g.id] }
  let under ← createIssue db { title := "Under it", parent := some secret.id }
  let _ ← createArtifact db secret.id
    { kind := "repository", payload := Json.mkObj [("url", "https://github.com/private/thing")] }
  check "a member inherits through a restricted ancestor"
    ((← repoOfIssue under.id (some #[g.id])) == some "github.com/private/thing")
  check "a non-member does not" ((← repoOfIssue under.id (some #[])).isNone)
  check "and neither does anonymous" ((← repoOfIssue under.id none).isNone)

  IO.println "Response compression"
  -- A gzip stream this decompresses to the input is checked from the outside, by
  -- `scripts/check-gzip.mjs`; what is checked here is the framing and the decision rule.
  let jsonish := String.join (List.replicate 400 "{\"id\":12,\"title\":\"a repeated title\"},")
  let compressed := gzipBytes jsonish.toUTF8 gzipLevel
  check "gzip magic bytes" (compressed[0]? == some 0x1f && compressed[1]? == some 0x8b)
  check "gzip deflate method" (compressed[2]? == some 0x08)
  check "gzip shrinks repetitive json" (compressed.size < jsonish.toUTF8.size / 4)
  check "gzip of empty input is a valid stream" ((gzipBytes ByteArray.empty gzipLevel).size > 0)
  check "compresses a large body for a client that accepts it"
    ((gzipIfWorthwhile jsonish true).isSome)
  check "sends plain to a client that does not accept gzip"
    ((gzipIfWorthwhile jsonish false).isNone)
  check "leaves a body below the threshold alone"
    ((gzipIfWorthwhile "{\"ok\":true}" true).isNone)
  -- Incompressible and over the threshold: the result would be larger, so it must be declined.
  let noisy := String.join ((List.range 1200).map (fun i => toString (i * 7919 % 100000)))
  check "declines when compression would not help"
    (match gzipIfWorthwhile noisy true with
     | some out => out.size < noisy.toUTF8.size
     | none => true)

  IO.println "Configuration"
  -- A configuration file is read as JSON, so what matters is that the nesting, the arrays of
  -- tables and the types survive the crossing.
  match ← Toml.parse "a = 1\n[t]\nb = [\"x\", \"y\"]\nc = true\n" with
  | .ok j => check "toml becomes json" (j.compress == "{\"a\":1,\"t\":{\"b\":[\"x\",\"y\"],\"c\":true}}")
  | .error e => check s!"toml becomes json ({e})" false
  match ← Toml.parse "[[f]]\nname = \"a\"\n\n[[f]]\nname = \"b\"\n" with
  | .ok j => check "array of tables is a json array" (j.compress == "{\"f\":[{\"name\":\"a\"},{\"name\":\"b\"}]}")
  | .error e => check s!"array of tables is a json array ({e})" false
  match ← Toml.parse "auth.google.clientId = \"g\"\n" with
  | .ok j => check "dotted key nests" (j.compress == "{\"auth\":{\"google\":{\"clientId\":\"g\"}}}")
  | .error e => check s!"dotted key nests ({e})" false
  check "toml syntax error reported" ((← Toml.parse "port = \n") matches .error _)
  -- Dates have no JSON counterpart and no setting is one; the reader says so rather than guessing.
  check "toml date refused" ((← Toml.parse "when = 1979-05-27\n") matches .error _)

  -- These read a file rather than the environment, and environment variables outrank it by
  -- design: an `ISSUES_…` variable exported in the shell running the tests will fail them.
  let cfgPath : System.FilePath := "/tmp/taxis-selftest-config.toml"
  let dotenvPath : System.FilePath := "/tmp/taxis-selftest-config.env"
  let noDotenv : System.FilePath := "/tmp/taxis-selftest-config.env.absent"
  let writeCfg (lines : List String) : IO Unit := IO.FS.writeFile cfgPath ("\n".intercalate lines)
  let throws (act : IO Unit) : IO Bool :=
    try do act; pure false
    catch _ => pure true
  writeCfg [
    "port = 9099", "host = \"0.0.0.0\"", "db = \"/tmp/taxis-selftest-cfg.sqlite\"",
    "frontendDir = \"public\"", "baseUrl = \"https://issues.example.com\"",
    "checkInterval = 30", "repoDepsTtl = 0", "verbose = true", "nonsense = 1",
    "", "[auth]", "password = \"hunter2\"", "adminEmails = [\"a@x.io\", \"b@x.io\"]",
    "devLogin = true", "typo = true",
    "", "[auth.google]", "clientId = \"gid\"", "clientSecret = \"gsecret\"",
    "", "[auth.github]", "clientId = \"ghid\"", "clientSecret = \"ghsecret\"",
    "", "[github]", "token = \"ghtok\"",
    "", "[[filestores]]", "name = \"fromtoml\"", "kind = \"s3\"",
    "endpoint = \"https://garage.example.com\"", "region = \"garage\"", "bucket = \"taxis\"",
    "accessKey = \"GK2\"", "secretKey = \"sk2\"", ""]
  let loaded ← Config.load (some cfgPath) noDotenv
  let c := loaded.config
  check "configuration file reported" (loaded.path == some cfgPath)
  check "port from file" (c.port == 9099)
  check "host from file" (c.host == "0.0.0.0")
  check "db path from file" (c.dbPath == "/tmp/taxis-selftest-cfg.sqlite")
  check "frontend dir from file" (c.frontendDir == "public")
  check "base url from file" (c.publicBaseUrl == "https://issues.example.com")
  check "check interval from file" (c.checkIntervalSeconds == 30)
  check "a zero ttl is kept, not defaulted" (c.repoDepsTtlSeconds == 0)
  check "verbose from file" c.verbose
  -- The shared password is no longer a sign-in method; an old file that still sets it starts,
  -- with a warning instead of an "unknown setting".
  check "a leftover auth.password is reported as deprecated, not unknown"
    (loaded.deprecated.size == 1 && !loaded.unknown.contains "auth.password")
  check "admin emails from an array" (c.adminEmails == ["a@x.io", "b@x.io"])
  check "dev login from file" c.devLogin
  check "[auth.google] becomes an OpenID Connect provider"
    (match c.oidcProvider? "google" with
     | some p => p.clientId == "gid" && p.clientSecret == some "gsecret" && p.issuer == googleIssuer
         && p.legacyGoogle && p.linkVerifiedEmail && p.callbackPath == "/auth/google/callback"
     | none => false)
  check "github oauth credentials from file"
    (c.githubClientId == some "ghid" && c.githubClientSecret == some "ghsecret")
  -- The two GitHub settings are easy to conflate, so the file keeps them apart: `[auth.github]`
  -- signs people in, `[github]` calls the API.
  check "github api token from its own section" (c.githubToken == some "ghtok")
  check "unknown settings reported, not fatal" (loaded.unknown == #["auth.typo", "nonsense"])
  match c.fileStores with
  | some stores =>
    check "[[filestores]] arrives as a json array" ((stores.getArr?.toOption.map (·.size)) == some 1)
    check "a store written as toml configures"
      ((← Plugins.configureFileStores stores).isEmpty && (← Plugins.fileStore? "fromtoml").isSome)
  | none => check "[[filestores]] arrives as a json array" false

  -- Store credentials must not reach the process-global config: the field is consumed at startup
  -- and blanked, and `currentConfig` is what code without an `AppContext` reads.
  check "file stores are kept out of the published config" ((← currentConfig).fileStores.isNone)

  -- `.env` sits between the environment and the file.
  IO.FS.writeFile dotenvPath "ISSUES_HOST=10.0.0.1\nISSUES_PORT=9100\n"
  let viaDotenv ← Config.load (some cfgPath) dotenvPath
  check "a .env value beats the configuration file"
    (viaDotenv.config.host == "10.0.0.1" && viaDotenv.config.port == 9100)
  check "the configuration file still fills the rest"
    (viaDotenv.config.githubToken == some "ghtok")
  -- A trailing comment in a `.env` used to be swallowed by a silent fallback to the default; now
  -- that a value which does not parse stops startup, it has to come off cleanly.
  IO.FS.writeFile dotenvPath "ISSUES_PORT=9100 # the port\nISSUES_HOST=\"10.0.0.2\" # quoted\n"
  let commented ← Config.load (some cfgPath) dotenvPath
  check "a trailing comment in a .env is not part of the value"
    (commented.config.port == 9100 && commented.config.host == "10.0.0.2")
  -- ...but a `#` that is part of the value stays part of it, in or out of quotes.
  IO.FS.writeFile dotenvPath "ISSUES_GITHUB_TOKEN=hunter#2\nISSUES_HOST=\"10.0.0.3 # not a comment\"\n"
  let hashes ← Config.load (some cfgPath) dotenvPath
  check "a # inside a .env value is kept"
    (hashes.config.githubToken == some "hunter#2"
      && hashes.config.host == "10.0.0.3 # not a comment")

  let loadFails (lines : List String) : IO Bool := do
    writeCfg lines
    throws (discard (Config.load (some cfgPath) noDotenv))
  check "a setting of the wrong type refuses to start" (← loadFails ["port = \"nope\""])
  check "a port outside the range refuses to start" (← loadFails ["port = 70000"])
  check "a decimal where a whole number belongs refuses to start" (← loadFails ["port = 8080.0"])
  -- `Json.compress` renders 8080.0 back as `8080`, so the message has to name the shape rather
  -- than print the value, or it reads "must be a whole number, but is 8080".
  writeCfg ["port = 8080.0"]
  let decimalMsg ←
    try do let _ ← Config.load (some cfgPath) noDotenv; pure ""
    catch e => pure (toString e)
  check "the decimal is described, not printed back"
    ((decimalMsg.splitOn "but is a decimal").length == 2)
  -- A blank admin email is not inert: it would match an actor created with an empty email and
  -- make it an administrator, and `[""]` is what an unfilled template variable leaves behind.
  writeCfg ["[auth]", "adminEmails = [\"\", \" a@x.io \", \"   \"]"]
  let blanks ← Config.load (some cfgPath) noDotenv
  check "blank admin emails are dropped and the rest trimmed"
    (blanks.config.adminEmails == ["a@x.io"])
  check "a non-boolean flag refuses to start" (← loadFails ["[auth]", "devLogin = \"yes\""])
  check "file stores that are not tables refuse to start" (← loadFails ["filestores = 3"])
  check "an unparseable file refuses to start" (← loadFails ["port = "])
  check "a configuration file that was asked for must exist"
    (← throws (discard (Config.load (some "/tmp/taxis-selftest-absent.toml") noDotenv)))

  writeCfg [""]
  let bare ← Config.load (some cfgPath) noDotenv
  check "settings absent from the file fall back to defaults"
    (bare.config.port == 8080 && bare.config.dbPath == "issues.sqlite" && !bare.config.devLogin
      && bare.config.repoDepsTtlSeconds == 3600)
  check "base url follows the port it defaults to"
    (bare.config.publicBaseUrl == "http://localhost:8080")
  check "private mode is off by default"
    (!bare.config.privateMode && bare.config.readGroups == [])

  writeCfg ["[auth]", "private = true", "devLogin = true",
    "readGroups = [\"staff\", \"contractors\"]"]
  let priv := (← Config.load (some cfgPath) noDotenv).config
  check "private mode from file" priv.privateMode
  check "read groups from an array" (priv.readGroups == ["staff", "contractors"])
  -- The spelling the environment variable is forced into, accepted in the file too, so moving a
  -- `.env` into the configuration file is not also a rewrite.
  writeCfg ["[auth]", "private = true", "devLogin = true", "readGroups = \"staff\""]
  check "read groups from a comma-separated string"
    ((← Config.load (some cfgPath) noDotenv).config.readGroups == ["staff"])
  -- A private instance with no way in answers 401 to everything and no route can change that: a
  -- broken instance rather than a locked one, so it stops startup like any other unusable setting.
  check "private mode with no way to sign in refuses to start"
    (← loadFails ["[auth]", "private = true"])
  check "a leftover password is not a way to sign in to a private instance"
    (← loadFails ["[auth]", "private = true", "password = \"hunter2\""])
  writeCfg ["[auth]", "password = \"hunter2\""]
  let leftover ← Config.load (some cfgPath) noDotenv
  check "an open instance with a leftover password starts, with a deprecation warning"
    (leftover.deprecated.size == 1 && leftover.unknown.isEmpty)
  writeCfg [""]
  check "no deprecation warning without the password"
    ((← Config.load (some cfgPath) noDotenv).deprecated.isEmpty)
  check "private mode with google configured starts"
    (!(← loadFails ["[auth]", "private = true", "", "[auth.google]",
        "clientId = \"g\"", "clientSecret = \"s\""]))
  check "private mode with github configured starts"
    (!(← loadFails ["[auth]", "private = true", "", "[auth.github]",
        "clientId = \"g\"", "clientSecret = \"s\""]))
  -- Half-configured OAuth reaches the consent screen and fails the exchange after it, so a guard
  -- that accepted a client id on its own would wave through the very lockout it exists to stop.
  check "private mode with a client id but no secret refuses to start"
    (← loadFails ["[auth]", "private = true", "", "[auth.google]", "clientId = \"g\""])
  check "private mode with a github client id but no secret refuses to start"
    (← loadFails ["[auth]", "private = true", "", "[auth.github]", "clientId = \"g\""])
  check "a google client id without its secret refuses to start even on an open instance"
    (← loadFails ["[auth.google]", "clientId = \"g\""])
  writeCfg ["[auth.google]", "clientId = \"g\"", "clientSecret = \"s\""]
  check "the pair is" ((← Config.load (some cfgPath) noDotenv).config.googleConfigured)
  -- `[]` means "no group restriction" deliberately; `[""]` is an unfilled template variable that
  -- would mean the same thing by accident, on the one setting where naming nothing opens up.
  check "an explicitly empty readGroups is allowed"
    (!(← loadFails ["[auth]", "private = true", "devLogin = true", "readGroups = []"]))
  check "a readGroups of only blanks refuses to start"
    (← loadFails ["[auth]", "private = true", "devLogin = true", "readGroups = [\"\"]"])
  check "a readGroups of only whitespace refuses to start"
    (← loadFails ["[auth]", "private = true", "devLogin = true", "readGroups = \"  \""])
  check "blanks alongside a real group are still just dropped"
    (!(← loadFails ["[auth]", "private = true", "devLogin = true",
        "readGroups = [\"\", \"staff\"]"]))
  check "a blank readGroups is not an error while the instance is open"
    (!(← loadFails ["[auth]", "readGroups = [\"\"]"]))
  check "private mode with dev login starts"
    (!(← loadFails ["[auth]", "private = true", "devLogin = true"]))
  -- The same file without `private` is a perfectly ordinary open instance, so the refusal has to
  -- be conditional on the mode rather than on the sign-in methods alone.
  check "no sign-in method is fine while the instance is open" (!(← loadFails ["[auth]"]))

  for f in [cfgPath, dotenvPath] do
    try IO.FS.removeFile f catch _ => pure ()
  -- The committed example is documentation that goes stale silently: a setting renamed in `Config`
  -- leaves it describing a key the server no longer reads, which `unknown` is exactly the check
  -- for. Run from the package root, as `lake test` does.
  if ← (System.FilePath.mk "config.example.toml").pathExists then
    let sample ← Config.load (some "config.example.toml") noDotenv
    check "the example configuration only names real settings" (sample.unknown == #[])
    check "the example configuration states the defaults"
      (sample.config.port == 8080 && sample.config.host == "127.0.0.1"
        && sample.config.repoDepsTtlSeconds == 3600 && !sample.config.devLogin
        && sample.config.fileStores.isNone)

  IO.println "Private mode"
  let plainActor : Actor := { id := ⟨1⟩, email := "a@x", displayName := "A", groups := #[⟨5⟩] }
  let adminActor : Actor := { plainActor with groups := #[], admin := true }
  check "anonymous may not read a private instance" (!mayReadGroups #[⟨5⟩] none)
  check "a member may read" (mayReadGroups #[⟨5⟩] (some plainActor))
  check "a non-member may not read" (!mayReadGroups #[⟨9⟩] (some plainActor))
  check "any one of several groups is enough" (mayReadGroups #[⟨9⟩, ⟨5⟩] (some plainActor))
  -- Otherwise one typo in `auth.readGroups` locks out the only account that could repair it.
  check "an admin may read whatever the groups say" (mayReadGroups #[⟨9⟩] (some adminActor))
  -- `auth.private` with no group named is a meaningful mode of its own: signing in is the gate.
  check "no group named admits any authenticated actor" (mayReadGroups #[] (some plainActor))
  check "no group named still excludes anonymous" (!mayReadGroups #[] none)

  -- Resolving `auth.readGroups` creates the group it names, so turning private mode on for a fresh
  -- instance does not require creating a group you can only create by starting the instance.
  let staff ← getOrCreateGroupByName db "staff"
  check "a read group is created if absent" (staff.name == "staff")
  check "resolving it again is the same group"
    ((← getOrCreateGroupByName db "staff").id == staff.id)
  check "a read group starts empty" ((← groupMemberCount db staff.id) == 0)
  let reader ← createActor db { email := "reader@x.io", displayName := "Reader", groups := #[staff.id] }
  check "membership is counted" ((← groupMemberCount db staff.id) == 1)
  check "the member is admitted" (mayReadGroups #[staff.id] (some reader))
  check "lookup by name finds it" (((← getGroupByName db "staff").map (·.id)) == some staff.id)
  check "lookup by name of an absent group is none" ((← getGroupByName db "nobody").isNone)

  IO.println "Visibility"
  let pub : Issue := { id := ⟨1⟩, title := "p", visibility := #[], createdAt := ⟨0⟩, updatedAt := ⟨0⟩ }
  let priv : Issue := { pub with visibility := #[⟨5⟩] }
  let member : Actor := { id := ⟨1⟩, email := "", displayName := "", groups := #[⟨5⟩] }
  let outsider : Actor := { member with groups := #[⟨9⟩] }
  check "public visible to anon" (visibleTo none pub)
  check "private hidden from anon" (!visibleTo none priv)
  check "private visible to member" (visibleTo (some member) priv)
  check "private hidden from outsider" (!visibleTo (some outsider) priv)

  IO.println "Inherited visibility"
  for (name, ok) in ← inheritedVisibilityChecks do check name ok

  IO.println "Actor privacy"
  for (name, ok) in ← actorPrivacyChecks do check name ok

  IO.println "OpenID Connect"
  for (name, ok) in idTokenChecks ++ malformedChecks ++ outboundChecks ++ clientAddrChecks ++ jwksChecks ++ discoveryChecks ++ oidcMiscChecks do check name ok
  for (name, ok) in ← oidcDbChecks do check name ok
  for (name, ok) in ← oidcEndToEndChecks do check name ok
  for (name, ok) in ← oidcLimitChecks do check name ok
  for (name, ok) in ← githubStateChecks do check name ok
  for (name, ok) in ← responseLimitChecks do check name ok
  for (name, ok) in ← crossOriginChecks do check name ok

  IO.println "Hardening"
  for (name, ok) in ← Taxis.Tests.hardeningChecks do check name ok
  for (name, ok) in ← Taxis.Tests.addressGuardChecks do check name ok

  IO.println "Static files"
  check "static: plain asset path served" (staticSegmentsSafe ["assets", "index-abc123.js"])
  check "static: root served" (staticSegmentsSafe [])
  check "static: parent segment refused" (!staticSegmentsSafe ["..", "etc", "passwd"])
  check "static: decoded slash refused" (!staticSegmentsSafe ["..%2F..%2Fetc%2Fpasswd".replace "%2F" "/"])
  check "static: decoded backslash refused" (!staticSegmentsSafe ["assets", "..\\..\\x"])
  check "static: decoded NUL refused" (!staticSegmentsSafe ["index.html\x00.js"])
  check "static: hidden name refused" (!staticSegmentsSafe [".env"])

  IO.println "Timestamp formatting"
  let iso (s : Int64) : String := Client.epochToIso8601Pure ⟨s⟩
  check "epoch zero" (iso 0 == "1970-01-01T00:00:00Z")
  check "leap day" (iso 951782400 == "2000-02-29T00:00:00Z")
  check "day after a leap day" (iso 951868800 == "2000-03-01T00:00:00Z")
  check "no leap day in 1900" (iso (-2203891200) == "1900-03-01T00:00:00Z")
  check "end of year" (iso 1767225599 == "2025-12-31T23:59:59Z")
  check "start of year" (iso 1767225600 == "2026-01-01T00:00:00Z")
  check "recent instant" (iso 1790672550 == "2026-09-29T09:02:30Z")
  check "one second before epoch" (iso (-1) == "1969-12-31T23:59:59Z")
  check "negative epoch" (iso (-86401) == "1969-12-30T23:59:59Z")
  check "IO wrapper agrees" ((← Client.epochToIso8601 ⟨1790672550⟩) == iso 1790672550)

  for (section_, checks) in cliChecks do
    IO.println section_
    for (name, ok) in checks do check name ok

  let n ← failures.get
  IO.println ""
  if n > 0 then
    IO.eprintln s!"{n} test(s) failed"
    IO.Process.exit 1
  else
    IO.println "all tests passed"
