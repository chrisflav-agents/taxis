# Changelog

Changes that affect API clients, operators or deployments. Most recent first.

## Unreleased

### Changed — may need action

- **Check credentials are no longer returned.** Responses carrying a check (`/issues/{id}/checks`,
  `/checks/{id}`, `/checks/{id}/run`, the issue detail's `attachedChecks`, the MCP issue tool) omit
  the values of secret config fields — the `json-endpoint` check's `authValue` — and list the
  secret fields that hold a value in a new `configSecrets` array. `PATCH /checks/{id}` keeps a
  stored secret the new config leaves out (or sends as `null`); send `""` to remove it. Plugin
  field specs (`/plugins`) carry `secret: true` on such fields.
- **`file` artifacts must name a key issued by `POST /filestores/{name}/upload-url`.** The key is
  bound to an issue — the one named by the new optional `issue` field of that request, or else the
  first one its uploader attaches it to — and an artifact may only name it on that issue. Download
  links are only signed for a key on its own issue. Keys written by hand for objects uploaded some
  other way are refused. Existing `file` artifacts are recorded against their issues on upgrade, so
  their links keep working.
- **GitHub sign-in no longer links to an existing actor by email by default.** A first GitHub
  sign-in whose email matches an existing actor (compared ignoring case) is refused unless
  `auth.github.linkVerifiedEmail = true` (`ISSUES_GITHUB_LINK_VERIFIED_EMAIL`), the same choice
  `linkVerifiedEmail` makes for OpenID Connect providers. Accounts already linked are unaffected.

### Fixed

- Checks are evaluated outside the database write lock: a slow check endpoint no longer delays
  other changes. The outcome of a run is dropped if the check's config was edited meanwhile.
