# taxis

taxis is an extensible issue tracker built in Lean 4, with a REST API backend and a TypeScript
(React) frontend.

## Architecture

- **Backend** — a Lean 4 REST API on the in-core [`Std.Http`](https://lean-lang.org) async
  server, persisting to SQLite via [`leansqlite`](https://github.com/leanprover/leansqlite)
  (bundled — no system SQLite needed). JSON (de)serialisation uses `Lean.Data.Json`.
- **Frontend** — a Vite + React + TypeScript single-page app in [`frontend/`](frontend),
  built to static assets and served by the backend.
- **Extensibility** — *artifacts* (things attached to an issue: a GitHub PR, a branch),
  *checks* (conditions like "CI passes on a branch"), *file-store backends* (how to reach one
  kind of object storage — see [File artifacts](#file-artifacts)), and the two halves of the
  repository dependency graph (*forges*, which read files out of repositories on one host, and
  *dependency providers*, which read dependencies out of one ecosystem's manifests) are all
  plugins. Each
  plugin is a module that registers a handler in an `initialize` block, so adding a kind is "add
  a module + import it" with no change to the core.

## Concepts

- **Actors** — people or bots; they authenticate through a linked OpenID Connect account (pyle,
  Google, …), a linked GitHub account, or an API token. An actor flagged as a **bot** is shown with a 🤖 marker wherever its name appears.
- **Groups** — sets of actors used as a visibility filter. An issue restricted to some groups is
  hidden from everyone outside them, and so is everything filed under it: visibility is inherited
  down the parent relation, so an issue is visible only if it and every one of its ancestors is.
  A hidden issue is absent everywhere — lists, search, the tree, the graph, breadcrumbs, sibling
  counts, notifications — and its comments, checks, artifacts and history with it; reading or
  changing it answers `404`, as for an issue that does not exist.
- **Labels** — reusable named tags (name + description), managed on their own page; an issue
  can carry any number of them.
- **Issues** — title, description, **goal** (a short condition that must be fulfilled to complete
  the issue), lifecycle state (`open`/`closed`/`completed`), labels, a single
  optional **parent** (a hierarchical/containment relation, cycle-checked up the parent chain),
  a set of **dependencies** (other issues it depends on — the dependency graph), assignees,
  visibility groups, artifacts, checks, and comments. The **Tree** view is built from the parent
  relation; the **Graph** view's edges are the dependencies, rendered as an interactive,
  pan/zoom canvas (scroll to zoom, drag to pan, hover a node to trace its edges, click to open).
- **Repositories** — a `repository` artifact attaches a source repository to an issue, and the
  **Repos** view draws the dependency graph over them: the nodes are the attached repositories,
  and an edge from A to B means A's package manifest requires B. Edges are derived per
  ecosystem — built in is `lake`, which reads a Lean repository's `lake-manifest.json` (skipping
  transitive `inherited` entries), falling back to its `lakefile.toml` or `lakefile.lean`. The
  artifact can pin a branch to read (`ref`) and an ecosystem (`ecosystem`); left blank, the
  default branch is read and the providers detect the ecosystem themselves. Reading manifests
  costs network requests, so results are cached (`repoDepsTtl`) and the view has a
  **Refresh** button. Only repositories on issues you can see enter the graph.
- **Comments** — a discussion thread on each issue; anyone signed in may comment, and a comment
  can be edited or removed by its author or an admin. Every issue is edited **inline** — clicking
  a field's pencil replaces just that block with an editor, leaving the rest of the page in place.
- **History** — every change to an issue is recorded as an **event**: edits to the title,
  description, goal, and comments surface as a small edit-history dropdown (🕓) next to the text,
  while the remaining changes (state, lock, parent, dependencies, assignees, visibility, labels,
  artifacts, checks) appear as a chronological **Activity** log, each attributed to its actor.
- **Artifacts / Checks** — extensible, plugin-backed (see above). Built-in check kinds include
  `github-ci` and `json-endpoint` (fetch a JSON URL and assert a condition on a value at a path).
  The `json-endpoint` check can send an authentication header (`authValue`, optionally under a
  custom `authHeader`) so it can reach a protected endpoint. The credential is never returned by the
  API: a check lists the credentials it holds in `configSecrets`, and an edit that leaves one out
  keeps it as long as `url` and `authHeader` stay the same — an edit changing either must send the
  credential again (send `""` to remove it). A request carrying the credential follows no
  redirects. The check only connects to addresses on the public internet — its host is resolved
  first, every address checked, on each redirect too — unless the host or address is listed in
  `checks.allowInternal`; it connects directly, not through `HTTPS_PROXY`. Its detail reports the
  HTTP status, content type, size, time taken and whether the condition held, not the value found.
- **Context** — a `context` artifact holds free-form prose *beside* an issue rather than in it:
  what was already tried, where the flake actually lives, what the build environment needs. It is
  folded away in the rail behind its title and unfolds as rendered markdown/LaTeX, so it
  keeps accumulating without crowding the description. See [Context artifacts](#context-artifacts).
- **API tokens** — bots authenticate with a personal access token (`Authorization: Bearer …`).
  Only a SHA-256 hash is stored; the secret is shown once, at creation. Manage your own under
  **Tokens** in the UI (`GET|POST /api/me/tokens`, `DELETE /api/me/tokens/:id`); an **admin** can
  mint a token for any other actor — e.g. a bot — from the Admin → Actors → *Tokens* dialog
  (`GET|POST /api/actors/:id/tokens`).

## Build & run

Prerequisites: [`elan`](https://github.com/leanprover/elan) (Lean toolchain manager), Node.js 22+,
and zlib's development headers (`zlib1g-dev` on Debian/Ubuntu, `zlib-devel` on Fedora, already
present in the macOS SDK) — the server compresses its own API responses, through `bindings/gzip.c`.

```bash
# Backend
lake exe cache get      # optional, if available
lake build

# Frontend
cd frontend && npm install && npm run build && cd ..

# Run (serves API under /api and the built SPA at /)
lake exe taxis
```

Then open <http://localhost:8080>. It runs with no configuration at all; to change anything, copy
`config.example.toml` to `config.toml` and edit it (see [Configuration](#configuration)).

For frontend development with hot reload, run `npm run dev` in `frontend/` (it proxies `/api`
to the backend on port 8080) and `lake exe taxis` in another terminal.

### Run with Docker

```bash
cd docker
cp .env.example .env   # fill in what you need
docker compose up --build
```

Builds the backend and frontend from source and runs the server at <http://localhost:8080>, with
the SQLite database persisted in `docker/data/` on the host (override the location with
`TAXIS_DATA_DIR`). Configuration (see below) is passed as
environment variables in `docker/docker-compose.yaml`; Compose automatically loads `docker/.env`
(not committed — see `docker/.env.example` for what's available and their defaults) to fill in
the `${VAR:-default}` placeholders there. To use a `config.toml` instead, uncomment the
`ISSUES_CONFIG` variable and the matching volume in `docker-compose.yaml`.

## Configuration

Configuration goes in a **`config.toml`** file, or in environment variables, or both. The server
reads `config.toml` from its working directory if it is there; `--config <path>` (or
`ISSUES_CONFIG`) names a different file, which then has to exist.

```toml
# config.toml — everything is optional; these are the defaults unless noted
port = 8080
host = "127.0.0.1"                        # bind address
db = "issues.sqlite"                      # SQLite database path
frontendDir = "frontend/dist"             # built frontend assets
baseUrl = "http://localhost:8080"         # public URL, used for the OAuth redirects
checkInterval = 0                         # background check sweep, in seconds (0 disables)
repoDepsTtl = 3600                        # repository dependency cache, in seconds (0 disables)
trustedProxies = []                       # reverse proxies whose X-Forwarded-For is believed

[checks]
allowInternal = []                        # internal hosts/ranges checks may fetch, e.g. ["10.0.0.0/8"]

[auth]
adminEmails = ["you@example.com"]         # granted admin on login (bootstrap)
devLogin = false                          # enables POST /api/auth/dev-login — never in production
private = false                           # nothing readable without a session — see Private mode
readGroups = []                           # groups that may read a private instance, by name

[auth.google]                             # when set, mutations require an authenticated session
clientId = "…"
clientSecret = "…"

[auth.github]                             # GitHub OAuth App, for signing in
clientId = "…"
clientSecret = "…"

[github]
token = "…"                               # token for GitHub API calls — see the warning below

[[filestores]]                            # zero or more; see File artifacts below
name = "primary"
kind = "s3"
endpoint = "https://s3.example.com"
region = "garage"
bucket = "taxis"
accessKey = "…"
secretKey = "…"
```

`[auth.github]` and `[github]` are easy to conflate but serve different purposes: the first is a
GitHub OAuth App used for **signing in**, the second is a personal-access token the server uses to
**call the GitHub API** on your behalf (importing issues, evaluating `github-ci` checks, reading
package manifests for the repository graph). They are configured independently of each other.

A file that fails to parse, holds a setting of the wrong type, or names a port outside 1–65535
stops startup with the line at fault. A key the server does not recognise is reported on stderr
and otherwise ignored, so a typo does not pass silently. On startup the server also logs which
file it read, which OpenID Connect providers and whether GitHub OAuth are configured, and the
redirect URIs it expects.

### Environment variables

Every setting also has an environment variable, which **takes precedence** over the file — which
is what lets a container override a baked-in configuration. Variables may be exported into the
shell or placed in a `.env` file in the working directory; the full order is environment, then
`.env`, then `config.toml`, then the defaults above.

| Variable | `config.toml` | Purpose |
| --- | --- | --- |
| `ISSUES_PORT` | `port` | Port to listen on |
| `ISSUES_HOST` | `host` | Address to bind to |
| `ISSUES_DB` | `db` | SQLite database path |
| `ISSUES_FRONTEND_DIR` | `frontendDir` | Directory of built frontend assets |
| `ISSUES_BASE_URL` | `baseUrl` | Public URL (used for the OAuth redirects) |
| `ISSUES_TRUSTED_PROXIES` | `trustedProxies` | Reverse proxies (addresses or CIDR ranges) whose `X-Forwarded-For` is believed — comma-separated in the variable, a list in the file. Empty ignores the header |
| `ISSUES_CHECKS_ALLOW_INTERNAL` | `checks.allowInternal` | Hosts, addresses or CIDR ranges a check may fetch from although they are internal (loopback, private, link-local, …) — comma-separated in the variable, a list in the file. Empty by default: checks reach public addresses only |
| `ISSUES_ADMIN_EMAILS` | `auth.adminEmails` | Emails granted admin on login — comma-separated in the variable, a list in the file |
| `ISSUES_DEV_LOGIN` | `auth.devLogin` | Enables `POST /api/auth/dev-login` for local use |
| `ISSUES_PRIVATE` | `auth.private` | Private mode: reads require a session too, not just writes |
| `ISSUES_READ_GROUPS` | `auth.readGroups` | Groups that may read a private instance — comma-separated in the variable, a list in the file |
| `ISSUES_OIDC` | `[[auth.oidc]]` | OpenID Connect providers — a JSON array in the variable (see [Sign-in with OpenID Connect](#sign-in-with-openid-connect-pyle-google-)) |
| `ISSUES_GOOGLE_CLIENT_ID` | `auth.google.clientId` | Deprecated: Google client id, read as an OpenID Connect provider named `google` |
| `ISSUES_GOOGLE_CLIENT_SECRET` | `auth.google.clientSecret` | Deprecated: its client secret |
| `ISSUES_GITHUB_CLIENT_ID` | `auth.github.clientId` | GitHub OAuth App client id; when set, mutations require auth |
| `ISSUES_GITHUB_CLIENT_SECRET` | `auth.github.clientSecret` | GitHub OAuth App client secret |
| `ISSUES_GITHUB_LINK_VERIFIED_EMAIL` | `auth.github.linkVerifiedEmail` | Link a GitHub sign-in to the existing actor with the same email (default `false`: refused) |
| `ISSUES_GITHUB_TOKEN` | `github.token` | Token for GitHub API calls (import, CI checks) — unrelated to the OAuth App above |
| `ISSUES_CHECK_INTERVAL` | `checkInterval` | Background check-sweep interval in seconds (`0` disables) |
| `ISSUES_REPO_DEPS_TTL` | `repoDepsTtl` | How long resolved repository dependencies stay cached, in seconds (`0` disables caching) |
| `ISSUES_FILESTORES` | `[[filestores]]` | File stores for `file` artifacts — a JSON array in the variable (see [File artifacts](#file-artifacts)) |
| `ISSUES_VERBOSE` | `verbose` | Log every request to stderr (also `--verbose`) |
| `ISSUES_CONFIG` | — | Path of the configuration file to read (also `--config`) |

A blank value counts as unset, so `ISSUES_GOOGLE_CLIENT_ID=` leaves Google OAuth off rather than
configuring it with an empty id — which is what makes the `${VAR:-}` placeholders in
`docker/docker-compose.yaml` safe to leave empty.

When neither an OpenID Connect provider nor GitHub OAuth is configured the API is open (single-user/local mode); when
either is, write operations require an authenticated session, and managing actors, groups, and
labels (plus running imports) additionally requires an **admin** actor.

Sign-in goes through an OpenID Connect provider or GitHub only (and `auth.devLogin` for local
development). The former shared-password sign-in has been removed: a configuration that still sets
`auth.password` or `ISSUES_CENTRAL_PASSWORD` starts with a deprecation warning and the setting has
no effect — except that a private instance with no other sign-in method refuses to start, as any
private instance without one does. An actor created through the password keeps its email, so it is
reached again by signing in with a provider that links by verified email (see
[Connecting an account to an actor](#connecting-an-account-to-an-actor)).

What a reader sees of *other* actors — from `GET /api/actors`, `GET /api/actors/:id`, an issue's
`assignedActors` and the MCP tool `taxis_list_actors` — depends on who is asking. Anonymous
readers of a public instance get only each actor's `id`, `displayName` and `bot` flag: enough to
name assignees and authors, never an email, a linked provider account or group membership.
Signed-in actors also see `email`, `groups` and `admin` (assignment pickers and `taxis actor list`
address people by email). The linked `githubId` is shown only to administrators and to the actor
themself, and linked OpenID Connect identities (their issuer and subject) only to administrators.

## Sign-in with OpenID Connect (pyle, Google, …)

taxis signs people in with any OpenID Connect provider, and with several at once: one
`[[auth.oidc]]` table per provider. Each gets a **Sign in with <label>** button.

```toml
baseUrl = "https://issues.example.com"

[auth]
adminEmails = ["you@example.com"]

[[auth.oidc]]
name = "pyle"                              # in the routes: /auth/oidc/pyle/login, …/callback
label = "pyle"                             # the button says "Sign in with pyle"
issuer = "https://auth.example.org"        # exactly as the provider's discovery document has it
clientId = "taxis"
clientSecret = "…"                         # leave out for a public client (PKCE only)
scopes = ["openid", "email", "profile"]    # the default
linkVerifiedEmail = false                  # see "Connecting an account to an actor" below
# prompt = "select_account"                # optional, passed to the authorization endpoint
```

The redirect URI to register with the provider is `<baseUrl>/auth/oidc/<name>/callback`; the server
prints it for each provider at startup. As an environment variable, `ISSUES_OIDC` holds the same
entries as a JSON array (`[{"name": "pyle", "issuer": "…", "clientId": "…"}]`), and replaces the
file's when set.

What the server does: it reads `<issuer>/.well-known/openid-configuration`, sends the browser to the
authorization endpoint with the authorization-code flow, **PKCE** (`S256`), a `state` and a `nonce`,
and exchanges the code at the token endpoint (`client_secret_basic`, or `client_secret_post` where
that is all the provider takes, or no secret for a public client). The **ID token** is verified
against the provider's JWKS — `RS256` or `ES256`; `alg: none` and HMAC algorithms are refused — and
must carry the configured issuer, this client in `aud` (and `azp`), a current `exp`/`iat`/`nbf`
(60 s of leeway) and the sign-in's nonce. A provider whose discovery document sets
`authorization_response_iss_parameter_supported` must name itself in its response (RFC 9207). The JWKS is cached and fetched again when a token names a key it
does not hold. The `state` is single-use, expires after ten minutes, and is honoured only in the
browser that started the sign-in (a fresh `__Host-taxis_oidc` cookie per sign-in; `taxis_oidc` on
plain-http development setups). If the ID token carries no email, the userinfo endpoint is asked,
when the provider has one. Requests to the provider are https only, redirects included (plain http
only to a provider on localhost), and bounded to 10 s and 1 MiB.

Anyone can start a sign-in, so starting them is limited per client: one address (one `/64` for
IPv6) may have 30 sign-ins with one provider under way at once, and is answered `429` beyond that
until some finish or expire. Behind a reverse proxy, list it in `trustedProxies` so the address is
read from its `X-Forwarded-For`; otherwise every visitor shares the proxy's allowance. Past 50000
sign-ins under way in total, the oldest are dropped rather than new ones refused.

### pyle

[pyle](https://github.com/chrisflav/pyle) requires PKCE for every client, which taxis always sends.
Register taxis there with the `email` scope, which pyle does not grant by default and taxis needs
(every actor has an address):

```sh
pyle client add taxis --name Taxis --redirect https://issues.example.com/auth/oidc/pyle/callback \
  --scope openid --scope profile --scope email
```

and configure the `[[auth.oidc]]` entry above with `issuer = "https://<pyle host>"` and the client
secret `client add` printed. pyle signs ID tokens with ES256 unless the client was registered with
`--rs256`; taxis verifies either. pyle marks every address verified (only its administrators set
them), so `linkVerifiedEmail = true` is safe for it if you want existing taxis actors to be matched
by address on their first pyle sign-in.

### Google

Google is an OpenID Connect provider like any other:

```toml
[[auth.oidc]]
name = "google"
label = "Google"
issuer = "https://accounts.google.com"
clientId = "…"
clientSecret = "…"
linkVerifiedEmail = true
prompt = "select_account"
```

In the [Google Cloud Console](https://console.cloud.google.com/) create an **OAuth 2.0 Client ID**
("Web application") with the redirect URI `<baseUrl>/auth/oidc/google/callback`.

**`[auth.google]` is deprecated** but still works: `[auth.google] clientId/clientSecret` (or
`ISSUES_GOOGLE_CLIENT_ID`/`ISSUES_GOOGLE_CLIENT_SECRET`) is read as exactly the entry above, except
that it keeps the old redirect URI `<baseUrl>/auth/google/callback` (and `/auth/google/login`), so
an existing Google client registration needs no change. Setting both `[auth.google]` and an
`[[auth.oidc]]` entry named `google` stops startup, as does `[auth.google]` with only one of the
two credentials. To move over, replace `[auth.google]` with the `[[auth.oidc]]` entry and add the
new redirect URI at Google.

Google sign-ins from before this version keep working: the server copies every Google account
linked to an actor (the old `actors.google_sub`) into an identity `(https://accounts.google.com,
sub)` the first time it starts, and that is exactly what Google's ID tokens carry.

### Connecting an account to an actor

An actor is linked to a provider account by the provider's stable pair **(issuer, sub)**, in the
`actor_identities` table; one actor may have several. On sign-in:

1. an `(issuer, sub)` that signed in before signs in as the same actor, whatever its email says now;
2. otherwise the provider's email must be marked verified (`email_verified: true`) — an unverified
   or missing address signs nobody in;
3. if an actor with that email exists, the account is linked to it **only if the provider has
   `linkVerifiedEmail = true`**; otherwise sign-in is refused, since the address belongs to an actor
   who has not shown they are this person;
4. otherwise a new actor is created.

A signed-in person can also link another provider account to themselves from the account menu
(**Link <label> account**, i.e. `POST /auth/oidc/<name>/link`, which answers the provider URL to go
to). A link is a lasting way into the account, so it takes the browser session (an API token is
refused), must come from the tracker's own pages (`Sec-Fetch-Site`/`Origin`), makes the provider ask
for a fresh sign-in (`prompt=login`), and is completed only while the browser is still signed in as
that actor. Everyone sees their own linked identities in the account menu and can unlink them there
(`GET` and `DELETE /api/me/identities`). Administrators see any actor's, and can unlink one, under
**Admin → Actors → Sign-ins** (`GET` and `DELETE /api/actors/:id/identities`); nobody else ever
sees a subject. `auth.adminEmails` grants admin on a
sign-in whose verified email is listed.

## Sign-in with GitHub

1. In GitHub, go to **Settings → Developer settings → OAuth Apps → New OAuth App** (a personal
   account or organization both work).
2. Set **Authorization callback URL** to `<baseUrl>/auth/github/callback` (e.g.
   `http://localhost:8080/auth/github/callback` for local use, or your public URL in production).
3. Generate a client secret, then put both credentials and your public URL in `config.toml`:

   ```toml
   baseUrl = "https://issues.example.com"

   [auth]
   adminEmails = ["you@example.com"]

   [auth.github]
   clientId = "…"
   clientSecret = "…"
   ```

   Note that this is `[auth.github]`, the OAuth App used for signing in — not `[github].token`,
   which is the personal-access token for API calls.

4. Click **Sign in with GitHub**. On the first login the server bootstraps admin for any email
   listed in `auth.adminEmails`.

Login requests the `read:user user:email` scopes. If the account's primary email isn't public, the
server falls back to `GET /user/emails` and uses the verified primary address from there instead —
either way, sign-in needs *some* verified email on the GitHub account.

A first GitHub sign-in whose email matches an actor that already exists (compared ignoring case) is
refused unless `auth.github.linkVerifiedEmail = true` (`ISSUES_GITHUB_LINK_VERIFIED_EMAIL`), in
which case it is linked to that actor — the same choice `linkVerifiedEmail` makes for an OpenID
Connect provider.

GitHub's OAuth is not OpenID Connect (it issues no ID token), so it stays a sign-in method of its
own. An account that signs in with GitHub can link an OpenID Connect provider from the account
menu, which is the way off GitHub sign-in should it be retired.

### Connecting a GitHub account to an actor

1. by the linked GitHub user id (`github_id`) if this account has logged in before;
2. otherwise by **email** — a pre-existing actor with the same email is *linked* (its `github_id`
   is filled in);
3. otherwise a new actor is created.

OpenID Connect providers and GitHub can be enabled at the same time; an actor may have OpenID
Connect identities and a `githubId` linked.

## Private mode

By default a taxis instance is **readable by anyone** and writable only by those who have signed
in. `auth.private` closes the reads too:

```toml
[auth]
private = true
```

Now every API route needs a session — issues, comments, the graphs, the actor list, `/mcp`, the
`/docs` API reference. Three things stay reachable without one, because they are what the sign-in
screen is made of: `GET /api/health`, `GET /api/session`, and the `/auth/**` sign-in routes
themselves. So do the built frontend assets — there is no signing in to an instance that will not
serve its own sign-in page.

New read routes are private automatically: the check is stated as "everything except those three"
rather than as a list of what it covers.

### Restricting to a group

`auth.private` on its own means *any* actor who can sign in may read. That is already the whole
answer when the sign-in method is itself the gate — say, a Google Workspace nobody outside the
company has an account in.

When it is not — with Google or GitHub sign-in, anyone at all can authenticate — name a group:

```toml
[auth]
private = true
readGroups = ["staff"]          # or ["staff", "contractors"]
```

Members of a named group may read; everyone else gets `403` however they signed in. **Membership
lives in the database, not here** — add and remove people under *Admin → Actors*, which takes
effect immediately and needs no restart. The setting only names which group is the gate.

Some details worth knowing:

- **Administrators may always read**, whatever the groups say. They can add themselves in any case,
  and without the exemption a single typo in `readGroups` locks everyone out of the instance
  including the one account that could repair it.
- **The group is created at startup** if it does not exist, so turning private mode on for a fresh
  instance is one setting rather than a chicken-and-egg.
- **It cannot be renamed or deleted** from the admin screens while it is named here. Either would
  silently lock the instance: the next start looks the name up, finds nothing, and creates a fresh
  empty group. The description stays editable.
- **Anyone can still sign in** — they simply see nothing. This is deliberate: it creates the actor
  row for you, so onboarding is "they sign in, you tick a box" rather than hand-creating actors and
  matching email addresses exactly.
- **Bots** are actors like any other. A bot whose API token should keep working on a private
  instance goes in the group too.
- **A read group is an ordinary group**, so it can also be used to restrict individual issues under
  *Visibility* — the two compose: the group gets you into the instance, per-issue visibility
  narrows things further within it.

The server refuses to start with `private = true` and no sign-in method configured, since every
route would answer `401` and nothing could ever change that. At startup it prints what is in force:

```
[taxis] private mode: on — read requires membership of "staff" (7 member(s)) (administrators always)
```

The member count is there because the failure this setting has is invisible from the inside: the
operator who just turned it on is an administrator, and administrators are admitted whatever the
group holds — so `(0 member(s))` is the only warning that nobody else can get in.

## File artifacts

A `file` artifact links an issue to a file held in an S3-compatible object store — a self-hosted
[Garage](https://garagehq.deuxfleurs.fr/) or [SeaweedFS](https://github.com/seaweedfs/seaweedfs),
an actual AWS bucket. The server never proxies file bytes: it mints **presigned URLs** (AWS
Signature v4), so uploads and downloads go straight between the browser and the bucket, and the
store's credentials never leave the server. Attaching a `file` artifact in the UI offers a drop
zone; the file is uploaded under a fresh `uploads/…` key and the artifact then records the store
name and object key. Rendering an artifact resolves that pair into a time-limited download link
(default 1 hour, `urlTtlSeconds`; signing times are rounded for cacheability, so a link can
outlive the TTL by up to an hour — never by more than the TTL itself), so nothing permanent or
secret is stored anywhere.

Stores are declared as `[[filestores]]` tables in `config.toml` — several can be configured at
once, and the attach dialogue lets you pick one (the first is the default):

```toml
[[filestores]]
name = "primary"
kind = "s3"
endpoint = "https://s3.example.com"
region = "garage"
bucket = "taxis"
accessKey = "…"
secretKey = "…"
prefix = "taxis/"
```

`name` is what `file` artifacts refer to, and `kind` selects the backend (file-store kinds are a
plugin, like artifact kinds; `s3` is built in). For `s3`: `region` is the signing region (Garage
calls it `s3_region`; AWS, the bucket's region); `prefix` (optional) is a key prefix everything
the tracker writes lives under; `pathStyle` (default `true`) addresses objects as
`endpoint/bucket/key` rather than `bucket.endpoint/key`; `urlTtlSeconds` (default 3600) is how
long download links stay valid.

The same stores can be given as a JSON array in `ISSUES_FILESTORES`, with the field names above —
which is how they are configured where there is no configuration file, as under Docker Compose:

```bash
ISSUES_FILESTORES='[{"name": "primary", "kind": "s3", "endpoint": "https://s3.example.com",
  "region": "garage", "bucket": "taxis", "accessKey": "…", "secretKey": "…", "prefix": "taxis/"}]'
```

A store that cannot be built is reported on startup and skipped; the others still come up, and
`file` artifacts pointing at the missing one degrade to a plain label instead of a link.

Direct browser uploads need a **CORS rule on the bucket** allowing `PUT` from the tracker's
origin (with the `Content-Type` header). Bots do the same via the API:
`POST /api/filestores/primary/upload-url` with `{"filename": …, "contentType": …, "issue": …}`,
`PUT` the bytes to the returned URL, then attach a `file` artifact with the returned key.

A `file` artifact can only name a key that endpoint issued. The key belongs to the issue named in
the request (or, without one, to the first issue its uploader attaches it to), an artifact may only
name it on that issue, and a download link is only signed for it there.

Anyone who can see an issue can follow its file links while they last; the object keys carry a
random component, so links can't be guessed, but a bucket should still not be publicly readable.

## Context artifacts

A `context` artifact attaches a block of prose to an issue without putting it *in* the issue. The
description says what the issue is and stays the thing a person reads; a context artifact carries
the material that would otherwise have to be rediscovered — the approach that was tried and
abandoned, the environment variable the build needs, what the last automated run learned. It is
mostly written by agents, for whoever (or whatever) picks the issue up next.

Two payload fields, both required:

| Field | Meaning |
| --- | --- |
| `title` | The one line the rail shows folded. Stored whole; shortened to 60 characters where it is displayed as a label, and ellipsised further to fit the rail. |
| `text` | The context itself. Markdown, with `$…$` LaTeX math. |

In the UI it sits in the issue's **Artifacts** rail as a single folded line — the badge and its
label — and unfolds in place, rendered exactly as descriptions and comments are: markdown, KaTeX
math, and the `#123` and `PR#123` references described below. Folded is the default, and the
point: context accumulates over the life of an issue, and none of it should compete with the
description for a reader's attention. The **Add**/**✎** dialogue gives it a full editor with a
*Preview* tab and `#`-reference autocomplete, so it can be written and revised by hand as easily
as by a bot.

Nothing is interpreted server-side — the payload is stored and handed back verbatim, and the rail's
label is the title, not a guess made out of the text. Naming a note is the one thing whoever wrote
it can do in five words and a reader cannot do without unfolding it, which is why the title is
required. Bots attach and revise context through the ordinary artifact endpoints:

```bash
curl -X POST http://localhost:8080/api/issues/42/artifacts \
  -H "Authorization: Bearer $TAXIS_TOKEN" -H 'Content-Type: application/json' \
  -d '{"kind": "context", "payload": {"title": "Repro", "text": "Fails only with `--jobs 1`.\n\nThe fixture leaks a temp dir; see #91."}}'
```

Context is not a hiding place: it is as visible as the issue it hangs off, subject to the same
visibility groups and to nothing else. Anything genuinely secret belongs somewhere else.

## References in prose

Descriptions, goals, comments and `context` artifacts are markdown, and two kinds of bare reference
written in them become links:

| Written | Becomes |
| --- | --- |
| `#123` | A link to issue 123 in this tracker, labelled with its title once that is known. |
| `PR#123` | A link to pull request 123 on the repository the issue is about. |

Which repository an issue *is about* is not something anyone has to restate on every issue: it is
the one named by one of the issue's own artifacts, or — failing that — by the nearest ancestor that
names one. Attach a `repository` to the issue standing for the project, and every issue filed under
it resolves `PR#123` against that repository; attach a different one lower down (a `github-pr`, a
`github-branch`, a `github-issue`, a `source` — anything that names a repository), and the nearest
attachment wins.
Whether a kind names a repository is the kind's own business, an optional `repo?` on its
`ArtifactHandler`, so a kind added later joins in with no change to the core. A repository is never
inherited through an ancestor you cannot see — and since visibility is inherited too, an issue
you can see has no such ancestor.

Nothing is guessed. A `PR#123` on an issue with no repository anywhere above it stays the text it
was written as, and so does one whose repository is on a forge that does not spell pull requests
`/pull/123` — a link that goes nowhere is worse than the words somebody typed. Code spans and
fenced blocks are left alone either way, so a code sample is never rewritten.

Both kinds are resolved lazily and by number: prose with no references costs no requests at all,
and prose that has them costs one small request each (`GET /issues/index` for the titles,
`GET /issues/repos` for the repository) rather than an index of the whole tracker. Teaching the
tracker another kind of reference is one `Linkifier` entry in `frontend/src/linkify.ts` — a pattern
and a rule for turning a match into a link.

## API overview

All endpoints are under `/api`. Responses are JSON. Interactive documentation (Swagger UI) is
served at **`/docs`**, backed by the OpenAPI spec at `GET /api/openapi.json`.

- `GET /health`, `GET /plugins`, `GET /graph`, `GET /openapi.json`
- `GET|POST /actors`, `GET|PATCH|DELETE /actors/:id`
- `GET|POST /groups`, `GET|PATCH|DELETE /groups/:id`
- `GET|POST /labels`, `GET|PATCH|DELETE /labels/:id`
- `GET /issues` (filters: `state`, `label` = label id, `q`, `assignee`; paging: `limit`, `offset`),
  `POST /issues`, `GET|PATCH|DELETE /issues/:id`, `GET /issues/:id/events`
- `GET /issues/page` — one page of list rows, cursor-paged; what the issue list reads
- `GET /issues/index` — issues as `{id, title, parent}`, i.e. what it takes to *name* one.
  `?ids=1,2,3` names a known handful, `?q=…` searches titles (or an issue number) for a picker;
  unfiltered it returns every visible issue, which grows with the tracker and is not what any page
  should ask for
- `GET /issues/repos` — which repository each of `?ids=1,2,3` is about: the one an artifact of
  the issue names, or the one named by an artifact of its nearest visible ancestor. What a `PR#123`
  written in an issue is resolved against
- `GET /issues/:id/ancestors` — the containment path above an issue, root first
- `POST /issues/:id/artifacts`, `PATCH|DELETE /artifacts/:id`
- `GET|POST /issues/:id/checks`, `POST /checks/:id/run`, `PATCH|DELETE /checks/:id`
- `GET|POST /issues/:id/comments`, `PATCH|DELETE /comments/:id`
- `GET|POST /me/tokens`, `DELETE /me/tokens/:id`, `GET|POST /actors/:id/tokens` (admin)
- `POST /import/github`, `POST /import/gdoc`
- `GET|DELETE /me/identities` — your own linked OpenID Connect identities; `DELETE` takes
  `?issuer=…&subject=…`
- `GET|DELETE /actors/:id/identities` (admin) — linked OpenID Connect identities; `DELETE` takes
  `?issuer=…&subject=…`
- Auth: `GET /auth/oidc/:name/login`, `POST /auth/oidc/:name/link` (link to the signed-in actor),
  `GET /auth/oidc/:name/callback`, `GET /auth/google/login` and `GET /auth/google/callback` (for the
  deprecated `[auth.google]`), `GET /auth/github/login`,
  `GET /auth/github/callback`, `POST /auth/logout`, `POST /auth/dev-login`,
  `GET /me`, `GET /session` (the current actor — `null` when signed
  out — plus which sign-in methods are configured, `oidcProviders` among them as
  `{name, label, loginPath}`; one request for what the top bar needs)

## Command-line client

The same `taxis` binary is also a client for a running server: `taxis <command> …` talks to the
REST API, while `taxis` with no command (or `taxis serve [--config FILE] [-v]`) runs the server as
before. It is meant for agents as much as people — every operation an agent needs to find, take,
work on, hand back and review an issue is an ordinary shell command, with `--help` on each.

```bash
lake build taxis            # .lake/build/bin/taxis
taxis --help                # every command
taxis issue claim --help    # one command's options, and the endpoints it calls
```

### Configuration

`~/.config/taxis/config.toml` (or `$XDG_CONFIG_HOME/taxis/config.toml`, or the file named by
`TAXIS_CONFIG` / `--config`):

```toml
url = "https://taxis.example.org"   # server base URL; the client appends /api/...
token = "issues_pat_…"              # an API token (Tokens page, or POST /api/me/tokens)
```

`TAXIS_URL` / `TAXIS_TOKEN` override the file, and `--url` / `--token` override both. Whenever a
token is configured it is sent as `Authorization: Bearer <token>` on every request — whatever its
value, so behind a credential-injecting proxy that replaces the header the configured token can be
a placeholder. Without a token, reads still work on an open instance and writes answer 401.

Requests are made with `curl`, so the standard proxy variables apply (`HTTPS_PROXY`,
`HTTP_PROXY`, `ALL_PROXY`, `NO_PROXY`, and the lower-case forms), and a custom CA is taken from
`CURL_CA_BUNDLE` or `SSL_CERT_FILE`. Method, headers and body are handed to curl on its standard
input, never as arguments, so the token does not show up in the process list.

### Commands

| Command | What it does | Calls |
| --- | --- | --- |
| `taxis issue list [--project ID] [--parent ID] [--status S] [--state S] [--label L]… [--assignee WHO] [-q TEXT] [--target-repo O/N] [--in-review] [--limit N]` | List issues. `--project` walks the parent tree; `--project P --status open` is the open, unclaimed work; `--in-review` is open, unclaimed issues with an attached PR | `GET /api/labels`, `GET /api/issues`, (`GET /api/actors`, `GET /api/issues/:id`) |
| `taxis issue show ID` | Status, claim, target, labels, assignees, visibility groups (by name), PRs, children, context-note titles, description, comments | `GET /api/issues/:id`, `GET /api/labels`, `GET /api/issues?parent=:id` |
| `taxis issue create --title T [-d TEXT \| --description-file F] [--project ID \| --parent ID] [--target-repo O/N --target-branch B] [--depends-on ID]… [--label L]… [--assignee WHO]… [--visibility GROUP]… [--goal G]` | Create an issue or sub-issue; `--visibility` limits it to members of those groups | `POST /api/issues`, (`GET /api/groups`) |
| `taxis issue edit ID [--title] [-d \| --description-file] [--goal] [--status S \| --state S] [--target-repo --target-branch \| --clear-target] [--depends-on ID… \| --no-dependencies] [--parent ID\|none] [--add-label L] [--remove-label L] [--add-assignee W] [--remove-assignee W] [--add-visibility GROUP] [--remove-visibility GROUP]` | Change only the named fields; labels, assignees and visibility groups are added/removed individually (no groups left = public) | `GET /api/issues/:id`, `GET /api/labels`, (`GET /api/groups`), `PATCH /api/issues/:id` |
| `taxis issue comment ID [TEXT] [-b TEXT \| --body-file F] [--approve \| --request-changes]` | Comment, optionally as a review | `POST /api/issues/:id/comments` |
| `taxis issue comments ID` | The comment thread | `GET /api/issues/:id/comments` |
| `taxis issue claim ID [--task ID] [--agent NAME] [--series S]` | Claim an open issue (fails with `already_claimed` if held) | `GET /api/issues/:id`, `POST /api/issues/:id/artifacts`, `PATCH /api/issues/:id` |
| `taxis issue release ID [--reason R] [--keep-state]` | Drop the claim and reopen | `DELETE /api/artifacts/:id`, `PATCH /api/issues/:id` |
| `taxis issue decide ID approve\|complete\|reject --notes TEXT` | Review verdict: a review comment, plus *complete* → completed, *reject* → reopened (both drop the claim) | `POST /api/issues/:id/comments`, `DELETE /api/artifacts/:id`, `PATCH /api/issues/:id` |
| `taxis issue split ID --child TITLE [--child-description D]… \| --children-file F [--reason R]` | Create sub-issues (inheriting the target) and drop the claim | `POST /api/issues`, `POST /api/issues/:id/comments`, `DELETE /api/artifacts/:id`, `PATCH /api/issues/:id` |
| `taxis issue attach-pr ID --repo O/N --number N --branch B` | Attach a pull request (puts the issue in review) | `POST /api/issues/:id/artifacts` |
| `taxis context list ID` | Context notes in full | `GET /api/issues/:id` |
| `taxis context add ID --title T (--text X \| --text-file F)` | Attach a context note | `POST /api/issues/:id/artifacts` |
| `taxis context update ID NOTE_ID [--title T] [--text X \| --text-file F]` | Rewrite a note in place | `GET /api/issues/:id`, `PATCH /api/artifacts/:id` |
| `taxis label list` | Labels | `GET /api/labels` |
| `taxis project list` / `taxis project show ID` / `taxis project create --title T [--target-repo --target-branch]` | Projects | `GET /api/issues?label=…`, `GET /api/issues/:id`, `POST /api/issues` |
| `taxis actor list` | Actors, by email | `GET /api/actors` |
| `taxis group list` | Groups (id and name), for `--visibility` | `GET /api/groups` |
| `taxis whoami` | The actor the token authenticates as | `GET /api/me` |
| `taxis config` | The resolved URL and where the token came from | — |

Every command takes `--json` (print the server's JSON instead of text) and the configuration
options. Text options ending in `-file` read standard input when given `-`. Ids may be written
`12` or `#12`. A `GROUP` is a group's name (case-insensitive) or its id.

Exit status: `0` on success; `1` when a request fails — the message is the HTTP status and the
server's own error, e.g. `taxis: HTTP 404: issue 999 not found` — or a claim is refused; `2` for
a usage mistake (unknown option, missing argument, unknown label, actor or group).

### Work conventions

The issue commands read and write the conventions an orchestrator (Orchestra) layers on taxis, so
a CLI-driven agent and the orchestrator see the same state:

- a **project** is an issue labelled `t-project`; its issues are its descendants;
- **status** is `open`/`claimed`/`completed`/`abandoned`: the issue's state (`closed` reads as
  abandoned), and for an open issue whether it carries `o-claimed`;
- a **claim** is a `session` artifact (`task_id`, `agent`, `claimed_at`) plus the `o-claimed`
  label. `--task` (default `$TAXIS_TASK_ID`, else `taxis-cli`) names the holder; `split` and
  `attach-pr` refuse when another task holds the claim. `o-claimed` and `t-project` cannot be set
  by `issue edit` — they are maintained by `claim`/`release` and `project create`, and must exist
  on the tracker (an administrator creates labels);
- the **target** repository/branch lives in a fenced ` ```orchestra-meta ` block at the end of the
  description, which the CLI strips when it shows the description and keeps when it rewrites it;
  an issue without one inherits its project's;
- attached **pull requests** are `github-pr` artifacts and **context notes** are `context`
  artifacts.

Merging an approved pull request is the orchestrator's job: `decide approve` only records the
review.

## MCP

`POST /mcp` serves the [Model Context Protocol](https://modelcontextprotocol.io) (Streamable
HTTP transport, JSON-RPC 2.0) — the same tools available in `taxis-plugin/` (list/create/update/
delete issues, comments, events, labels, actors), backed by the same handlers as the REST API
above, not a separate implementation. It's part of this server, not a standalone process: running
`lake exe taxis` or the Docker image serves it automatically on whatever host/port already serves
`/api`, so it's reachable remotely wherever the rest of the server is (no extra container, port,
or startup step needed). Authentication is the same `Authorization: Bearer <token>` as the REST
API; reads work without one in open mode, writes always need one once any login method is
configured. See `taxis-plugin/README.md` for the tool list and example client configs.

## Tests

```bash
lake test
```

Runs JSON round-trip, database, plugin-registry, and visibility tests, and the command-line
client's argument parsing, configuration, request building and work-convention planning.

## Design notes

- **Visibility** — an issue is visible if it has no visibility groups (public) or the viewer
  shares one of its groups. Visibility is **not** inherited from parent issues in this version.
- **Full-text search** is `LIKE`-based, because the bundled SQLite is built without FTS5.
