import Taxis.Json

/-!
# OpenAPI specification

A hand-written OpenAPI 3.0 document describing the REST API, served at `GET /api/openapi.json`
and rendered by Swagger UI at `/docs`.
-/

open Lean

namespace Taxis.Server.OpenApi

private def obj := Json.mkObj
private def arr (xs : List Json) : Json := Json.arr xs.toArray
private def str (s : String) : Json := Json.str s
private def jtrue : Json := Json.bool true
private def ref (name : String) : Json := obj [("$ref", str s!"#/components/schemas/{name}")]
private def typ (t : String) : Json := obj [("type", str t)]
private def nullable (t : String) : Json := obj [("type", str t), ("nullable", jtrue)]
private def arrayOf (items : Json) : Json := obj [("type", str "array"), ("items", items)]
/-- A `$ref` that may also be null. OpenAPI 3.0 cannot put `nullable` beside a `$ref`, so the
    reference goes inside an `allOf` — the documented way to say this. -/
private def nullableRef (name : String) : Json := obj [("nullable", jtrue), ("allOf", arr [ref name])]
private def enumStr (vals : List String) : Json := obj [("type", str "string"), ("enum", arr (vals.map str))]

private def schemaObj (fields : List (String × Json)) (required : List String := []) : Json :=
  obj ([("type", str "object"), ("properties", obj fields)]
    ++ (if required.isEmpty then [] else [("required", arr (required.map str))]))

private def idParam : Json :=
  obj [("name", str "id"), ("in", str "path"), ("required", jtrue), ("schema", typ "integer")]
private def pathParam (name desc : String) : Json :=
  obj [("name", str name), ("in", str "path"), ("required", jtrue), ("schema", typ "string"),
    ("description", str desc)]
private def queryParam (name desc : String) : Json :=
  obj [("name", str name), ("in", str "query"), ("schema", typ "string"), ("description", str desc)]

private def jsonBody (schema : Json) : Json :=
  obj [("required", jtrue), ("content", obj [("application/json", obj [("schema", schema)])])]
private def jsonResp (desc : String) (schema : Json) : Json :=
  obj [("description", str desc), ("content", obj [("application/json", obj [("schema", schema)])])]
private def emptyResp (desc : String) : Json := obj [("description", str desc)]
/-- `resp` carrying `X-Next-Offset`, which a list endpoint sends with a full page. -/
private def withNextOffsetHeader (resp : Json) : Json :=
  resp.setObjVal! "headers" (obj [("X-Next-Offset", obj [
    ("description", str "Sent when this page is full: the `offset` the next page starts at. Absent on the last page"),
    ("schema", typ "integer")])])

private def responses (rs : List (String × Json)) : Json :=
  obj (rs ++ [("default", jsonResp "Error" (ref "Error"))])

private def operation (tag summary : String) (params : List Json) (body : Option Json)
    (resps : List (String × Json)) : Json :=
  obj ([("tags", arr [str tag]), ("summary", str summary)]
    ++ (if params.isEmpty then [] else [("parameters", arr params)])
    ++ (match body with | some b => [("requestBody", b)] | none => [])
    ++ [("responses", responses resps)])

private def schemas : Json := obj [
  ("Error", schemaObj [("error", typ "string")]),
  ("Actor", schemaObj [("id", typ "integer"), ("email", typ "string"), ("displayName", typ "string"),
    ("groups", arrayOf (typ "integer")), ("githubId", nullable "string"),
    ("admin", typ "boolean"), ("bot", typ "boolean")]),
  -- What `/actors`, `/actors/{id}` and an issue's `assignedActors` return: reduced by reader.
  ("PublicActor", obj [("type", str "object"),
    ("description", str ("An actor as the reader may see it. Anonymous readers get only id, displayName \
      and bot. Signed-in readers also get email, groups and admin. githubId is included only for \
      administrators and for the actor themself; linked OpenID Connect identities only through \
      /me/identities, for the actor themself, and /actors/{id}/identities, for administrators.")),
    ("properties", obj [("id", typ "integer"), ("displayName", typ "string"), ("bot", typ "boolean"),
      ("email", typ "string"), ("groups", arrayOf (typ "integer")), ("admin", typ "boolean"),
      ("githubId", nullable "string")]),
    ("required", arr ([str "id", str "displayName", str "bot"]))]),
  ("ActorInput", schemaObj [("email", typ "string"), ("displayName", typ "string"),
    ("groups", arrayOf (typ "integer")), ("githubId", typ "string"),
    ("admin", typ "boolean"), ("bot", typ "boolean")] ["email", "displayName"]),
  ("ActorUpdate", schemaObj [("email", typ "string"), ("displayName", typ "string"),
    ("groups", arrayOf (typ "integer")), ("githubId", typ "string"),
    ("admin", typ "boolean"), ("bot", typ "boolean")]),
  ("Identity", schemaObj [("actorId", typ "integer"), ("provider", typ "string"),
    ("issuer", typ "string"), ("subject", typ "string"), ("email", nullable "string"),
    ("createdAt", typ "integer"), ("lastUsedAt", nullable "integer")]),
  ("OidcProvider", schemaObj [("name", typ "string"), ("label", typ "string"),
    ("loginPath", typ "string")]),
  ("Group", schemaObj [("id", typ "integer"), ("name", typ "string"), ("description", nullable "string")]),
  ("GroupInput", schemaObj [("name", typ "string"), ("description", typ "string")] ["name"]),
  ("Label", schemaObj [("id", typ "integer"), ("name", typ "string"), ("description", nullable "string"),
    ("color", typ "string")]),
  ("LabelInput", schemaObj [("name", typ "string"), ("description", typ "string"), ("color", typ "string")] ["name"]),
  ("Artifact", schemaObj [("id", typ "integer"), ("kind", typ "string"), ("payload", typ "object")]),
  ("ArtifactInput", schemaObj [("kind", typ "string"), ("payload", typ "object")] ["kind"]),
  -- The patch body is not the input body: a kind is fixed at attach time, so `payload` is the
  -- whole of what an edit carries and `kind`, when sent at all, is an assertion that it still
  -- agrees. Declaring `ArtifactInput` here made the one field the endpoint does not want the
  -- one field the spec demanded.
  ("ArtifactPatch", schemaObj [("kind", typ "string"), ("payload", typ "object")] []),
  -- `config` without its secret fields; `configSecrets` names the ones that hold a value.
  ("Check", schemaObj [("id", typ "integer"), ("kind", typ "string"), ("config", typ "object"),
    ("configSecrets", arrayOf (typ "string")),
    ("status", enumStr ["pending", "passing", "failing", "error"]), ("detail", nullable "string"),
    ("lastRun", nullable "integer")]),
  ("CheckInput", schemaObj [("kind", typ "string"), ("config", typ "object")] ["kind"]),
  ("Issue", schemaObj [("id", typ "integer"), ("title", typ "string"), ("description", typ "string"),
    ("goal", typ "string"),
    ("state", enumStr ["open", "closed", "completed"]), ("locked", typ "boolean"),
    ("labels", arrayOf (typ "integer")), ("parent", nullable "integer"),
    ("dependencies", arrayOf (typ "integer")),
    ("assignees", arrayOf (typ "integer")), ("artifacts", arrayOf (typ "integer")),
    ("visibility", arrayOf (typ "integer")), ("checks", arrayOf (typ "integer")),
    ("createdAt", typ "integer"), ("updatedAt", typ "integer")]),
  ("IssueInput", schemaObj [("title", typ "string"), ("description", typ "string"),
    ("goal", typ "string"),
    ("state", enumStr ["open", "closed", "completed"]), ("locked", typ "boolean"),
    ("labels", arrayOf (typ "integer")), ("parent", nullable "integer"),
    ("dependencies", arrayOf (typ "integer")),
    ("assignees", arrayOf (typ "integer")), ("visibility", arrayOf (typ "integer"))] ["title"]),
  ("IssueUpdate", schemaObj [("title", typ "string"), ("description", typ "string"),
    ("goal", typ "string"),
    ("state", enumStr ["open", "closed", "completed"]), ("locked", typ "boolean"),
    ("labels", arrayOf (typ "integer")), ("parent", nullable "integer"),
    ("dependencies", arrayOf (typ "integer")),
    ("assignees", arrayOf (typ "integer")), ("visibility", arrayOf (typ "integer"))]),
  ("Comment", schemaObj [("id", typ "integer"), ("issueId", typ "integer"), ("authorId", nullable "integer"),
    ("authorName", nullable "string"), ("body", typ "string"), ("createdAt", typ "integer"), ("updatedAt", typ "integer")]),
  ("CommentInput", schemaObj [("body", typ "string")] ["body"]),
  ("Event", schemaObj [("id", typ "integer"), ("issueId", typ "integer"), ("actorId", nullable "integer"),
    ("actorName", nullable "string"), ("actorBot", typ "boolean"), ("kind", typ "string"),
    ("data", typ "object"), ("createdAt", typ "integer")]),
  ("ApiToken", schemaObj [("id", typ "integer"), ("actorId", typ "integer"), ("name", typ "string"),
    ("tokenPrefix", typ "string"), ("createdAt", typ "integer"), ("lastUsed", nullable "integer")]),
  ("ApiTokenCreated", schemaObj [("token", ref "ApiToken"), ("secret", typ "string")]),
  ("IssueIndexEntry", schemaObj [("id", typ "integer"), ("title", typ "string"),
    ("parent", nullable "integer")]),
  ("RepoRef", schemaObj [("host", typ "string"), ("owner", typ "string"), ("name", typ "string")]),
  ("IssueRepo", schemaObj [("issue", typ "integer"), ("repo", nullableRef "RepoRef")]),
  ("SiblingNav", schemaObj [("position", typ "integer"), ("count", typ "integer"),
    ("prev", nullable "object"), ("next", nullable "object")]),
  ("IssueDetail", schemaObj [("issue", ref "Issue"), ("assignedActors", arrayOf (ref "PublicActor")),
    ("issueLabels", arrayOf (ref "Label")), ("attachedArtifacts", arrayOf (ref "Artifact")),
    ("attachedChecks", arrayOf (ref "Check")), ("comments", arrayOf (ref "Comment")),
    ("events", arrayOf (ref "Event")), ("ancestors", arrayOf (ref "IssueIndexEntry")),
    ("siblings", ref "SiblingNav")]),
  ("PluginKind", schemaObj [("kind", typ "string"), ("fields", arrayOf (typ "object"))]),
  ("Plugins", schemaObj [("artifactKinds", arrayOf (ref "PluginKind")), ("checkKinds", arrayOf (ref "PluginKind")),
    ("repoDepsKinds", arrayOf (typ "string"))]),
  ("GraphNode", schemaObj [("id", typ "integer"), ("title", typ "string"), ("state", typ "string"),
    ("locked", typ "boolean"), ("labels", arrayOf (typ "integer")), ("parent", nullable "integer"),
    ("dependencies", arrayOf (typ "integer")), ("assignees", arrayOf (typ "integer")),
    ("deadline", nullable "integer")]),
  ("Graph", schemaObj [("nodes", arrayOf (ref "GraphNode")),
    ("truncated", obj [("type", str "boolean"),
      ("description", str "True when there were more visible issues than the 20000 nodes drawn")])]),
  ("RepoNode", schemaObj [("id", typ "string"), ("url", typ "string"), ("name", typ "string"),
    ("issues", arrayOf (typ "integer")), ("attached", typ "boolean"),
    ("ecosystem", nullable "string"), ("error", nullable "string")]),
  ("RepoEdge", schemaObj [("source", typ "string"), ("target", typ "string"),
    ("via", typ "string"), ("detail", nullable "string")]),
  ("RepoGraph", schemaObj [("nodes", arrayOf (ref "RepoNode")), ("edges", arrayOf (ref "RepoEdge"))]),
  ("FileStore", schemaObj [("name", typ "string"), ("kind", typ "string")]),
  ("UploadUrl", schemaObj [("url", typ "string"), ("key", typ "string"), ("store", typ "string"),
    ("headers", typ "object")]),
  ("Deleted", schemaObj [("deleted", typ "boolean")])
]

private def paths : Json := obj [
  ("/health", obj [("get", operation "System" "Health check" [] none
    [("200", jsonResp "OK" (schemaObj [("status", typ "string"), ("version", typ "string")]))])]),
  ("/openapi.json", obj [("get", operation "System" "This OpenAPI document" [] none
    [("200", jsonResp "OpenAPI spec" (typ "object"))])]),
  ("/plugins", obj [("get", operation "System" "List registered artifact and check kinds" [] none
    [("200", jsonResp "Plugin kinds" (ref "Plugins"))])]),
  ("/filestores", obj [("get", operation "Files" "The configured file stores" [] none
    [("200", jsonResp "File stores" (arrayOf (ref "FileStore")))])]),
  ("/filestores/{name}/upload-url", obj [("post", operation "Files"
    "Mint a presigned upload URL; PUT the file there, then attach a `file` artifact with the returned key"
    [obj [("name", str "name"), ("in", str "path"), ("required", jtrue), ("schema", typ "string")]]
    (some (jsonBody (schemaObj [("filename", typ "string"), ("contentType", typ "string"),
      ("issue", obj [("type", str "integer"),
        ("description", str "The issue the file is for. The returned key can then only be attached there; without it the key is bound to the first issue its uploader attaches it to")])]
      ["filename"])))
    [("200", jsonResp "Upload target" (ref "UploadUrl"))])]),
  ("/graph", obj [("get", operation "Issues" "Visible issues as graph nodes, carrying both edge relations (dependencies and parent): at most 20000, with `truncated` set when there were more" [] none
    [("200", jsonResp "Graph" (ref "Graph"))])]),
  ("/repo-graph", obj [("get", operation "Repositories" "Dependency graph of attached repositories"
    [queryParam "external" "Include dependencies on repositories that are not attached"] none
    [("200", jsonResp "Repository graph" (ref "RepoGraph"))])]),
  ("/repo-graph/refresh", obj [("post", operation "Repositories" "Discard cached dependency resolutions. Administrators only" [] none
    [("200", jsonResp "Refreshed" (schemaObj [("refreshed", typ "boolean")])),
     ("403", jsonResp "Not an administrator" (ref "Error"))])]),

  ("/me", obj [("get", operation "Auth" "The current authenticated actor" [] none
    [("200", jsonResp "Actor" (ref "Actor")), ("401", emptyResp "Not authenticated")])]),
  ("/session", obj [("get", operation "Auth" "The current actor (null when signed out), which sign-in methods are configured, and whether you may read this instance" [] none
    [("200", jsonResp "Session" (schemaObj [("actor", nullable "object"),
      ("oidcProviders", arrayOf (ref "OidcProvider")),
      ("googleEnabled", typ "boolean"),
      ("githubEnabled", typ "boolean"), ("private", typ "boolean"),
      ("canRead", typ "boolean")]))])]),
  ("/auth/oidc/{name}/login", obj [("get", operation "Auth" "Start an OpenID Connect sign-in with a configured provider. With Accept: application/json, answers the URL to send the browser to instead of redirecting there. Limited per client address: 429 when too many are under way from one"
    [pathParam "name" "Provider name"] none
    [("302", emptyResp "Redirect to the provider"),
     ("200", jsonResp "Where to go (Accept: application/json)" (schemaObj [("url", typ "string")])),
     ("429", emptyResp "Too many sign-ins under way from this client; see Retry-After")])]),
  ("/auth/oidc/{name}/link", obj [("post", operation "Auth" "Start linking that provider's account to the actor of the browser session (not an API token); from the tracker's own pages only. Answers the URL to send the browser to"
    [pathParam "name" "Provider name"] none
    [("200", jsonResp "Where to go" (schemaObj [("url", typ "string")]))])]),
  ("/auth/oidc/{name}/callback", obj [("get", operation "Auth" "OpenID Connect redirect URI"
    [pathParam "name" "Provider name", queryParam "code" "Authorization code", queryParam "state" "State of the sign-in"] none
    [("302", emptyResp "Redirect with session cookie")])]),
  ("/auth/google/login", obj [("get", operation "Auth" "Deprecated alias of /auth/oidc/google/login, for [auth.google]" [] none
    [("302", emptyResp "Redirect")])]),
  ("/auth/google/callback", obj [("get", operation "Auth" "Redirect URI of [auth.google]" [queryParam "code" "Authorization code"] none
    [("302", emptyResp "Redirect with session cookie")])]),
  ("/auth/github/login", obj [("get", operation "Auth" "Redirect to GitHub consent" [] none
    [("302", emptyResp "Redirect")])]),
  ("/auth/github/callback", obj [("get", operation "Auth" "OAuth callback" [queryParam "code" "Authorization code"] none
    [("302", emptyResp "Redirect with session cookie")])]),
  ("/auth/logout", obj [("post", operation "Auth" "Destroy the current session" [] none
    [("200", emptyResp "Logged out")])]),
  ("/auth/dev-login", obj [("post", operation "Auth" "Development-only email login (gated by auth.devLogin / ISSUES_DEV_LOGIN)"
    [] (some (jsonBody (schemaObj [("email", typ "string"), ("displayName", typ "string")] ["email"])))
    [("200", jsonResp "Session" (schemaObj [("actor", ref "Actor")]))])]),

  ("/actors", obj [
    ("get", operation "Actors" "List actors" [] none [("200", jsonResp "Actors" (arrayOf (ref "PublicActor")))]),
    ("post", operation "Actors" "Create an actor" [] (some (jsonBody (ref "ActorInput")))
      [("201", jsonResp "Created" (ref "Actor"))])]),
  ("/actors/{id}", obj [
    ("get", operation "Actors" "Fetch an actor" [idParam] none [("200", jsonResp "Actor" (ref "PublicActor")), ("404", emptyResp "Not found")]),
    ("patch", operation "Actors" "Update an actor" [idParam] (some (jsonBody (ref "ActorUpdate"))) [("200", jsonResp "Actor" (ref "Actor"))]),
    ("delete", operation "Actors" "Delete an actor" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/groups", obj [
    ("get", operation "Groups" "List groups" [] none [("200", jsonResp "Groups" (arrayOf (ref "Group")))]),
    ("post", operation "Groups" "Create a group" [] (some (jsonBody (ref "GroupInput"))) [("201", jsonResp "Created" (ref "Group"))])]),
  ("/groups/{id}", obj [
    ("get", operation "Groups" "Fetch a group" [idParam] none [("200", jsonResp "Group" (ref "Group"))]),
    ("patch", operation "Groups" "Update a group" [idParam] (some (jsonBody (ref "GroupInput"))) [("200", jsonResp "Group" (ref "Group"))]),
    ("delete", operation "Groups" "Delete a group" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/labels", obj [
    ("get", operation "Labels" "List labels" [] none [("200", jsonResp "Labels" (arrayOf (ref "Label")))]),
    ("post", operation "Labels" "Create a label" [] (some (jsonBody (ref "LabelInput"))) [("201", jsonResp "Created" (ref "Label"))])]),
  ("/labels/{id}", obj [
    ("get", operation "Labels" "Fetch a label" [idParam] none [("200", jsonResp "Label" (ref "Label"))]),
    ("patch", operation "Labels" "Update a label" [idParam] (some (jsonBody (ref "LabelInput"))) [("200", jsonResp "Label" (ref "Label"))]),
    ("delete", operation "Labels" "Delete a label" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/issues", obj [
    ("get", operation "Issues" "List issues"
      [queryParam "state" "Filter by state (open/closed/completed)", queryParam "label" "Filter by label id",
       queryParam "q" "LIKE text search on title/description", queryParam "assignee" "Filter by assignee id",
       queryParam "parent" "Filter to the direct children of this issue id",
       queryParam "summary" "Set to 1 to omit the description and goal fields from each row",
       queryParam "limit" "Maximum number of issues to return: 1000 when not given, and at most 1000",
       queryParam "offset" "Number of issues to skip"]
      none [("200", withNextOffsetHeader (jsonResp "Issues" (arrayOf (ref "Issue"))))]),
    ("post", operation "Issues" "Create an issue" [] (some (jsonBody (ref "IssueInput"))) [("201", jsonResp "Created" (ref "Issue"))])]),
  ("/issues/index", obj [
    ("get", operation "Issues" "Visible issues as {id, title, parent} — enough to name an issue in a breadcrumb trail or a picker. Filtered, this names a known handful or searches for one; unfiltered it returns the visible issues a page of at most 5000 at a time (follow X-Next-Offset for the rest)"
      [queryParam "ids" "Comma-separated issue ids: name exactly these (at most 1000 per request)",
       queryParam "q" "Search titles by substring, or an issue by its number (capped at 50 matches unless limit says otherwise)",
       queryParam "limit" "Maximum number of entries to return (at most 200 with a search, at most 5000 without; 5000 when not given)",
       queryParam "offset" "Number of entries to skip"]
      none [("200", withNextOffsetHeader (jsonResp "Issue index" (arrayOf (ref "IssueIndexEntry"))))])]),
  ("/issues/repos", obj [
    ("get", operation "Issues" "Which repository each of the named issues is about: the one an artifact of the issue names, or — failing that — the one named by an artifact of its nearest visible ancestor. `repo` is null where nothing up the chain names one"
      [queryParam "ids" "Comma-separated issue ids: answer for exactly these (at most 100 per request)"]
      none [("200", jsonResp "Issue repositories" (arrayOf (ref "IssueRepo")))])]),
  ("/issues/{id}", obj [
    ("get", operation "Issues" "Fetch an issue with related entities" [idParam] none
      [("200", jsonResp "Issue detail" (ref "IssueDetail")), ("404", emptyResp "Not found")]),
    ("patch", operation "Issues" "Update an issue (rejected on locked fields)" [idParam] (some (jsonBody (ref "IssueUpdate")))
      [("200", jsonResp "Issue" (ref "Issue")), ("422", jsonResp "Validation error" (ref "Error"))]),
    ("delete", operation "Issues" "Delete an issue" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),
  ("/issues/{id}/ancestors", obj [("get", operation "Issues" "The containment path above an issue, root first, excluding the issue itself. Empty for an issue the reader may not see; visibility is inherited down the containment tree, so the path of a visible issue is visible in full"
    [idParam] none [("200", jsonResp "Ancestors" (arrayOf (ref "IssueIndexEntry")))])]),
  ("/issues/{id}/events", obj [("get", operation "Issues" "The recorded history (audit trail) of an issue"
    [idParam] none [("200", jsonResp "Events" (arrayOf (ref "Event")))])]),

  ("/issues/{id}/artifacts", obj [("post", operation "Artifacts" "Attach an artifact to an issue"
    [idParam] (some (jsonBody (ref "ArtifactInput"))) [("201", jsonResp "Created" (ref "Artifact")), ("422", jsonResp "Unknown kind or invalid payload" (ref "Error"))])]),
  ("/artifacts/{id}", obj [
    ("patch", operation "Artifacts" "Replace an artifact's payload (its kind cannot change)"
      [idParam] (some (jsonBody (ref "ArtifactPatch"))) [("200", jsonResp "Updated" (ref "Artifact")), ("422", jsonResp "Changed kind or invalid payload" (ref "Error"))]),
    ("delete", operation "Artifacts" "Delete an artifact" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/issues/{id}/checks", obj [
    ("get", operation "Checks" "List checks on an issue" [idParam] none [("200", jsonResp "Checks" (arrayOf (ref "Check")))]),
    ("post", operation "Checks" "Attach a check to an issue" [idParam] (some (jsonBody (ref "CheckInput"))) [("201", jsonResp "Created" (ref "Check"))])]),
  ("/checks/{id}/run", obj [("post", operation "Checks" "Evaluate a check now" [idParam] none [("200", jsonResp "Updated check" (ref "Check"))])]),
  ("/checks/{id}", obj [
    ("patch", operation "Checks" "Replace a check's config (its kind cannot change; the check goes back to pending)"
      [idParam] (some (jsonBody (ref "CheckInput"))) [("200", jsonResp "Updated" (ref "Check")), ("422", jsonResp "Changed kind or invalid config" (ref "Error"))]),
    ("delete", operation "Checks" "Delete a check" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/issues/{id}/comments", obj [
    ("get", operation "Comments" "List comments on an issue" [idParam] none [("200", jsonResp "Comments" (arrayOf (ref "Comment")))]),
    ("post", operation "Comments" "Post a comment on an issue" [idParam] (some (jsonBody (ref "CommentInput"))) [("201", jsonResp "Created" (ref "Comment"))])]),
  ("/comments/{id}", obj [
    ("patch", operation "Comments" "Edit a comment (author or admin only)" [idParam] (some (jsonBody (ref "CommentInput"))) [("200", jsonResp "Updated" (ref "Comment"))]),
    ("delete", operation "Comments" "Delete a comment (author or admin only)" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/me/tokens", obj [
    ("get", operation "Auth" "List your API tokens" [] none [("200", jsonResp "Tokens" (arrayOf (ref "ApiToken")))]),
    ("post", operation "Auth" "Create an API token; the secret is shown only once" []
      (some (jsonBody (schemaObj [("name", typ "string")]))) [("201", jsonResp "Created" (ref "ApiTokenCreated"))])]),
  ("/me/tokens/{id}", obj [("delete", operation "Auth" "Revoke one of your API tokens" [idParam] none [("200", jsonResp "Deleted" (ref "Deleted"))])]),

  ("/me/identities", obj [
    ("get", operation "Auth" "List your own linked OpenID Connect identities" [] none [("200", jsonResp "Identities" (arrayOf (ref "Identity")))]),
    ("delete", operation "Auth" "Unlink one of your own OpenID Connect identities"
      [queryParam "issuer" "Issuer", queryParam "subject" "Subject"] none [("200", emptyResp "Unlinked")])]),
  ("/actors/{id}/identities", obj [
    ("get", operation "Auth" "List an actor's linked OpenID Connect identities (admin only)" [idParam] none [("200", jsonResp "Identities" (arrayOf (ref "Identity")))]),
    ("delete", operation "Auth" "Unlink one of an actor's OpenID Connect identities (admin only)"
      [idParam, queryParam "issuer" "Issuer", queryParam "subject" "Subject"] none [("200", emptyResp "Unlinked")])]),
  ("/actors/{id}/tokens", obj [
    ("get", operation "Auth" "List another actor's API tokens (admin only)" [idParam] none [("200", jsonResp "Tokens" (arrayOf (ref "ApiToken")))]),
    ("post", operation "Auth" "Mint an API token for another actor, e.g. a bot (admin only); the secret is shown only once" [idParam]
      (some (jsonBody (schemaObj [("name", typ "string")]))) [("201", jsonResp "Created" (ref "ApiTokenCreated"))])]),

  ("/import/github", obj [("post", operation "Import" "Import issues from a GitHub repository"
    [] (some (jsonBody (schemaObj [("owner", typ "string"), ("repo", typ "string"), ("state", typ "string")] ["owner", "repo"])))
    [("201", jsonResp "Import result" (schemaObj [("imported", typ "integer"), ("issueIds", arrayOf (typ "integer"))]))])]),
  ("/import/gdoc", obj [("post", operation "Import" "Import one issue per line of text (or a Google Doc)"
    [] (some (jsonBody (schemaObj [("text", typ "string"), ("docId", typ "string"), ("accessToken", typ "string")])))
    [("201", jsonResp "Import result" (schemaObj [("imported", typ "integer"), ("issueIds", arrayOf (typ "integer"))]))])])
]

/-- Standalone Swagger UI page pointed at the spec above. Swagger UI comes from a CDN, pinned to
    one exact release, and the browser only runs it if its bytes match the `integrity` hashes
    below (Subresource Integrity). To upgrade, change the version in both URLs and replace both
    hashes with `sha384-` and the base64 SHA-384 of the new files
    (`openssl dgst -sha384 -binary FILE | base64`). -/
def docsHtml : String :=
  "<!doctype html>
<html lang='en'>
<head>
  <meta charset='utf-8'/>
  <meta name='viewport' content='width=device-width, initial-scale=1'/>
  <title>taxis API</title>
  <link rel='stylesheet' href='https://unpkg.com/swagger-ui-dist@5.36.0/swagger-ui.css'
    integrity='sha384-z/AtSaOHGn5MJ5auAHXUypohywlIWLBZo1jeGmhdpVIbCnFhxAH92cwdV41oyINc' crossorigin='anonymous'/>
</head>
<body>
  <div id='swagger-ui'></div>
  <script src='https://unpkg.com/swagger-ui-dist@5.36.0/swagger-ui-bundle.js'
    integrity='sha384-fUpRgC19yPykTqzdrUbdAg8NTiu16NEKf9U12J+IJWCg8/1mEI8f2+PEIz60Wyd+' crossorigin='anonymous'></script>
  <script>
    window.onload = function () {
      window.ui = SwaggerUIBundle({ url: '/api/openapi.json', dom_id: '#swagger-ui' });
    };
  </script>
</body>
</html>"

/-- The complete OpenAPI 3.0 document. -/
def spec : Json := obj [
  ("openapi", str "3.0.3"),
  ("info", obj [("title", str "taxis API"), ("version", str "0.1.0"),
    ("description", str "REST API for taxis, the Lean issue tracker. All endpoints are served under `/api`.")]),
  ("servers", arr [obj [("url", str "/api")]]),
  ("tags", arr (["Issues", "Comments", "Labels", "Actors", "Groups", "Artifacts", "Checks", "Import", "Auth", "System"].map
    (fun t => obj [("name", str t)]))),
  ("paths", paths),
  ("components", obj [("schemas", schemas)])
]

end Taxis.Server.OpenApi
