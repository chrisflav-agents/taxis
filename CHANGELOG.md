# Changelog

Notable changes to taxis. Breaking changes are marked **BREAKING** or listed under "Changed — may
need action".

## Unreleased

### Removed

- **BREAKING**: the shared-password sign-in. `POST /auth/password-login` is gone, the "Sign in with
  Password" button with it, and `/session` and `/health` no longer report `centralPasswordEnabled`.
  Sign-in goes through an OpenID Connect provider (`[[auth.oidc]]`) or GitHub (`[auth.github]`).
  A configuration that still sets `auth.password` or `ISSUES_CENTRAL_PASSWORD` keeps starting, with
  a deprecation warning, and the setting has no effect; a private instance whose only sign-in
  method was the password now refuses to start until another one is configured.

### Changed — may need action

- **json checks: internal addresses are refused unless allowlisted; response bodies are no
  longer shown.** A `json-endpoint` check resolves its host first and connects only to an address
  it has checked — on every redirect too — refusing loopback, link-local, private, shared and
  other non-global addresses (and their IPv4-mapped IPv6 forms). An endpoint that is meant to be
  internal is allowed by listing its host or address range in the new `checks.allowInternal`
  setting (`ISSUES_CHECKS_ALLOW_INTERNAL`), empty by default. These requests connect directly and
  do not go through `HTTP_PROXY`/`HTTPS_PROXY`. The check detail now records the HTTP status,
  content type, size, time taken and the outcome of the comparison — no longer the value found in
  the response — and a failed fetch is reported with a short fixed message.
- **Check credentials are no longer returned.** Responses carrying a check (`/issues/{id}/checks`,
  `/checks/{id}`, `/checks/{id}/run`, the issue detail's `attachedChecks`, the MCP issue tool) omit
  the values of secret config fields — the `json-endpoint` check's `authValue` — and list the
  secret fields that hold a value in a new `configSecrets` array. `PATCH /checks/{id}` keeps a
  stored secret the new config leaves out (or sends as `null`) as long as the fields it belongs
  with are unchanged — for `authValue`, `url` and `authHeader`; an edit changing one of them must
  send the secret again and is refused otherwise. Send `""` to remove it. Plugin field specs
  (`/plugins`) carry `secret: true` on such fields and name those fields in `boundTo`. A
  `json-endpoint` request that carries a credential no longer follows redirects: the endpoint must
  answer at the configured URL.
- **`file` artifacts must name a key issued by `POST /filestores/{name}/upload-url`.** The key is
  bound to an issue — the one named by the new optional `issue` field of that request, or else the
  first one its uploader attaches it to — and an artifact may only name it on that issue. Download
  links are only signed for a key on its own issue. Keys written by hand for objects uploaded some
  other way are refused. Existing `file` artifacts are recorded against their issues on upgrade, so
  their links keep working.
- **GitHub sign-in no longer links to an existing actor by email by default.** A first GitHub
  sign-in whose email matches an existing actor (compared ignoring case) is refused — the browser
  is sent back to the tracker, which shows why next to the sign-in buttons — unless
  `auth.github.linkVerifiedEmail = true` (`ISSUES_GITHUB_LINK_VERIFIED_EMAIL`), the same choice
  `linkVerifiedEmail` makes for OpenID Connect providers. Accounts already linked are unaffected.
  OpenID Connect sign-ins and `adminEmails` now compare addresses ignoring case as well.

- **Everyone signs in again once after upgrading.** Sessions are now stored under the SHA-256
  digest of their token (like API tokens); sessions stored before cannot be converted and are
  removed by the migration.
- **On https the session cookie is named `__Host-issues_session`** (it was `issues_session`, which
  remains the name over plain http). Scripts that send the cookie by name need the new one.
- **`POST /auth/dev-login` no longer returns `token`.** The session is carried by the `HttpOnly`
  cookie it sets; the body is `{actor}`.

- **List endpoints answer bounded pages.** `GET /issues` returns at most 1000 issues per request
  (the default, when no `limit` is given); `GET /me/notifications` at most 500;
  `GET /issues/index` without `q` at most 5000 (it now also takes `offset`) and at most 1000
  `ids`. A full page carries `X-Next-Offset`, the `offset` of the next one. The MCP
  `taxis_list_issues` tool returns 100 issues unless asked for more. `GET /graph` draws at most
  20000 issues and says `truncated` when there were more. The command-line client (and
  `Taxis.Client.listIssues`) pages through `/issues` itself, following `X-Next-Offset`, so a
  `limit` above the page size is still met in full.
- **`POST /repo-graph/refresh` needs an administrator.**

### Fixed

- Checks are evaluated outside the database write lock: a slow check endpoint no longer delays
  other changes. The outcome of a run is dropped if the check's config was edited meanwhile, or
  if a run of the same check that started later has already written its outcome. At most eight
  check evaluations run at once; further runs wait for one to finish.
- Expired sessions are removed hourly by a maintenance loop that runs whatever else is configured.
- OpenID Connect signing keys are read again once they are an hour old, as well as when a token
  names a key that is not in the cached set. If reading them again fails, the keys read before
  stay in use.
- Every response carries `X-Content-Type-Options: nosniff` and `Referrer-Policy: same-origin`.
- The `/docs` page loads Swagger UI 5.36.0 exactly, with Subresource Integrity hashes.
