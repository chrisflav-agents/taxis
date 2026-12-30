import Taxis.Db.Connection

/-!
# Schema and migrations

The schema is applied idempotently (`CREATE TABLE IF NOT EXISTS`) and versioned through a
`schema_version` table so it can evolve without manual database edits. Foreign keys carry
`ON DELETE CASCADE` so deleting an issue/actor/group cleans up its join rows. Every foreign-key
column is indexed to keep graph and assignment queries fast.

Full-text search is done with `LIKE` because the bundled SQLite amalgamation is built without
the FTS5 extension.
-/

namespace Taxis.Db

/-- The schema version this build expects. -/
def schemaVersion : Int64 := 17

/-- The complete DDL, safe to run repeatedly. -/
def schemaSql : String :=
  "
  CREATE TABLE IF NOT EXISTS schema_version (version INTEGER NOT NULL);

  CREATE TABLE IF NOT EXISTS actors (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    email TEXT NOT NULL UNIQUE,
    display_name TEXT NOT NULL,
    github_id TEXT UNIQUE,
    admin INTEGER NOT NULL DEFAULT 0,
    bot INTEGER NOT NULL DEFAULT 0
  );

  -- OpenID Connect identities: a provider's stable (issuer, subject) pair, linked to one actor.
  -- An actor may have several, from one provider or many.
  CREATE TABLE IF NOT EXISTS actor_identities (
    issuer TEXT NOT NULL,
    subject TEXT NOT NULL,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    provider TEXT NOT NULL,
    email TEXT,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    last_used_at INTEGER,
    PRIMARY KEY (issuer, subject)
  );
  CREATE INDEX IF NOT EXISTS idx_actor_identities_actor ON actor_identities(actor_id);

  -- OpenID Connect sign-ins under way: what the callback for `state` must check, written when the
  -- browser is sent to the provider and consumed (deleted) when it comes back.
  CREATE TABLE IF NOT EXISTS oidc_logins (
    state TEXT PRIMARY KEY,
    provider TEXT NOT NULL,
    nonce TEXT NOT NULL,
    verifier TEXT NOT NULL,
    binding TEXT NOT NULL,
    link_actor_id INTEGER REFERENCES actors(id) ON DELETE CASCADE,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    -- Who started it (`Http.clientKey`), which is what the limit per client counts.
    client TEXT NOT NULL DEFAULT ''
  );

  CREATE TABLE IF NOT EXISTS groups (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    name TEXT NOT NULL UNIQUE,
    description TEXT
  );

  CREATE TABLE IF NOT EXISTS actor_groups (
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    group_id INTEGER NOT NULL REFERENCES groups(id) ON DELETE CASCADE,
    PRIMARY KEY (actor_id, group_id)
  );
  CREATE INDEX IF NOT EXISTS idx_actor_groups_group ON actor_groups(group_id);

  CREATE TABLE IF NOT EXISTS issues (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    title TEXT NOT NULL,
    description TEXT NOT NULL DEFAULT '',
    goal TEXT NOT NULL DEFAULT '',
    state TEXT NOT NULL DEFAULT 'open',
    locked INTEGER NOT NULL DEFAULT 0,
    label TEXT,
    parent_id INTEGER REFERENCES issues(id) ON DELETE SET NULL,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    updated_at INTEGER NOT NULL DEFAULT (unixepoch())
  );
  CREATE INDEX IF NOT EXISTS idx_issues_state ON issues(state);
  CREATE INDEX IF NOT EXISTS idx_issues_parent ON issues(parent_id);
  -- The three orders the issue list can be read in. Without them every page of the list is a full
  -- table scan into a temporary B-tree: at ten thousand issues that is 41 ms for the default order
  -- against 0.7 ms with the index, and the cost is 2.4% of the database on disk and about 3 µs per
  -- issue written. `updated_at DESC, id DESC` doubles as the key the list pages on, so a cursor
  -- walks the index instead of counting rows with OFFSET.
  CREATE INDEX IF NOT EXISTS idx_issues_updated ON issues(updated_at DESC, id DESC);
  CREATE INDEX IF NOT EXISTS idx_issues_title ON issues(title COLLATE NOCASE, id);
  -- The index over `deadline` cannot live here: that column is added by an `ALTER` below, so on a
  -- freshly created database it does not exist yet when this runs.

  CREATE TABLE IF NOT EXISTS labels (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    name TEXT NOT NULL UNIQUE,
    description TEXT,
    color TEXT NOT NULL DEFAULT '#6b7280'
  );

  CREATE TABLE IF NOT EXISTS issue_labels (
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    label_id INTEGER NOT NULL REFERENCES labels(id) ON DELETE CASCADE,
    PRIMARY KEY (issue_id, label_id)
  );
  CREATE INDEX IF NOT EXISTS idx_issue_labels_label ON issue_labels(label_id);

  CREATE TABLE IF NOT EXISTS issue_dependencies (
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    depends_on_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    PRIMARY KEY (issue_id, depends_on_id)
  );
  CREATE INDEX IF NOT EXISTS idx_issue_dependencies_dep ON issue_dependencies(depends_on_id);

  CREATE TABLE IF NOT EXISTS issue_assignees (
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    PRIMARY KEY (issue_id, actor_id)
  );
  CREATE INDEX IF NOT EXISTS idx_issue_assignees_actor ON issue_assignees(actor_id);

  CREATE TABLE IF NOT EXISTS issue_visibility (
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    group_id INTEGER NOT NULL REFERENCES groups(id) ON DELETE CASCADE,
    PRIMARY KEY (issue_id, group_id)
  );
  CREATE INDEX IF NOT EXISTS idx_issue_visibility_group ON issue_visibility(group_id);

  CREATE TABLE IF NOT EXISTS artifacts (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    kind TEXT NOT NULL,
    payload TEXT NOT NULL DEFAULT 'null'
  );
  CREATE INDEX IF NOT EXISTS idx_artifacts_issue ON artifacts(issue_id);

  -- Object keys this server handed out for uploads to a file store, who asked for each, and the
  -- issue it belongs to once a `file` artifact claims it (or as soon as it is minted, when the
  -- upload named its issue). A `file` artifact can only name a key recorded here, and only on its
  -- own issue, and a download link is only signed for a key recorded against the artifact's issue.
  CREATE TABLE IF NOT EXISTS file_uploads (
    store TEXT NOT NULL,
    object_key TEXT NOT NULL,
    actor_id INTEGER REFERENCES actors(id) ON DELETE SET NULL,
    issue_id INTEGER REFERENCES issues(id) ON DELETE CASCADE,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    PRIMARY KEY (store, object_key)
  );
  CREATE INDEX IF NOT EXISTS idx_file_uploads_issue ON file_uploads(issue_id);

  CREATE TABLE IF NOT EXISTS checks (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    kind TEXT NOT NULL,
    config TEXT NOT NULL DEFAULT 'null',
    status TEXT NOT NULL DEFAULT 'pending',
    detail TEXT,
    last_run INTEGER
  );
  CREATE INDEX IF NOT EXISTS idx_checks_issue ON checks(issue_id);

  CREATE TABLE IF NOT EXISTS sessions (
    id TEXT PRIMARY KEY,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    expires_at INTEGER NOT NULL
  );
  CREATE INDEX IF NOT EXISTS idx_sessions_actor ON sessions(actor_id);

  CREATE TABLE IF NOT EXISTS comments (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    author_id INTEGER REFERENCES actors(id) ON DELETE SET NULL,
    body TEXT NOT NULL,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    updated_at INTEGER NOT NULL DEFAULT (unixepoch())
  );
  CREATE INDEX IF NOT EXISTS idx_comments_issue ON comments(issue_id);
  CREATE INDEX IF NOT EXISTS idx_comments_author ON comments(author_id);

  CREATE TABLE IF NOT EXISTS events (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    actor_id INTEGER REFERENCES actors(id) ON DELETE SET NULL,
    kind TEXT NOT NULL,
    data TEXT NOT NULL DEFAULT '{}',
    created_at INTEGER NOT NULL DEFAULT (unixepoch())
  );
  CREATE INDEX IF NOT EXISTS idx_events_issue ON events(issue_id);
  CREATE INDEX IF NOT EXISTS idx_events_author ON events(actor_id);

  CREATE TABLE IF NOT EXISTS api_tokens (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    name TEXT NOT NULL DEFAULT '',
    token_hash TEXT NOT NULL UNIQUE,
    prefix TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    last_used INTEGER
  );
  CREATE INDEX IF NOT EXISTS idx_api_tokens_actor ON api_tokens(actor_id);

  -- Participants opt in (explicitly, or automatically as creator/assignee) to notifications
  -- about an issue's activity.
  CREATE TABLE IF NOT EXISTS issue_participants (
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    PRIMARY KEY (issue_id, actor_id)
  );
  CREATE INDEX IF NOT EXISTS idx_issue_participants_actor ON issue_participants(actor_id);

  -- One row per (recipient, activity): fanned out from events/comments to every participant of
  -- the issue except whoever triggered the activity.
  CREATE TABLE IF NOT EXISTS notifications (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    kind TEXT NOT NULL,
    data TEXT NOT NULL DEFAULT '{}',
    read INTEGER NOT NULL DEFAULT 0,
    done INTEGER NOT NULL DEFAULT 0,
    created_at INTEGER NOT NULL DEFAULT (unixepoch())
  );
  CREATE INDEX IF NOT EXISTS idx_notifications_actor ON notifications(actor_id, read);
  CREATE INDEX IF NOT EXISTS idx_notifications_issue ON notifications(issue_id);

  -- An explicit ask for `actor_id` to review an issue, independent of assignment.
  -- `resolved_at` is set once that actor posts a review, or the request is withdrawn/fulfilled.
  CREATE TABLE IF NOT EXISTS review_requests (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    issue_id INTEGER NOT NULL REFERENCES issues(id) ON DELETE CASCADE,
    actor_id INTEGER NOT NULL REFERENCES actors(id) ON DELETE CASCADE,
    requested_by INTEGER REFERENCES actors(id) ON DELETE SET NULL,
    created_at INTEGER NOT NULL DEFAULT (unixepoch()),
    resolved_at INTEGER
  );
  CREATE INDEX IF NOT EXISTS idx_review_requests_issue ON review_requests(issue_id);
  CREATE INDEX IF NOT EXISTS idx_review_requests_actor ON review_requests(actor_id);
  "

/-- A single-column row holding the stored schema version. -/
private structure VersionRow where
  version : Int64
deriving SQLite.Row, Inhabited

/-- Apply the schema and record its version. Idempotent, and applies incremental column
    additions to databases created by an older schema version. -/
def migrate (db : Conn) : IO Unit := do
  db.exec schemaSql
  let previous := (← (← db query!"SELECT version FROM schema_version LIMIT 1" as VersionRow).toArray)[0]?
  -- v17: sessions are stored under the digest of their token rather than the token itself. The
  -- ones stored before cannot be converted into a form a browser's cookie would find, so they end:
  -- everyone signs in once more.
  if previous.any (·.version < 17) then
    db.exec "DELETE FROM sessions"
  -- Later versions added columns to existing tables. `CREATE TABLE IF NOT EXISTS` won't add a
  -- column to an existing table, so ensure them here; each `ALTER` errors harmlessly if the
  -- column already exists.
  try db.exec "ALTER TABLE labels ADD COLUMN color TEXT NOT NULL DEFAULT '#6b7280'" catch _ => pure ()
  try db.exec "ALTER TABLE issues ADD COLUMN locked INTEGER NOT NULL DEFAULT 0" catch _ => pure ()
  try db.exec "ALTER TABLE actors ADD COLUMN admin INTEGER NOT NULL DEFAULT 0" catch _ => pure ()
  try db.exec "ALTER TABLE actors ADD COLUMN bot INTEGER NOT NULL DEFAULT 0" catch _ => pure ()
  try db.exec "ALTER TABLE issues ADD COLUMN parent_id INTEGER" catch _ => pure ()
  -- v7 split the old many-to-many `issue_parents` (which modelled dependency edges) into a single
  -- hierarchical `parent_id` plus an `issue_dependencies` table. Migrate the old edges, which were
  -- dependencies, into the new table, then retire the old one.
  try db.exec "INSERT OR IGNORE INTO issue_dependencies (issue_id, depends_on_id)
    SELECT child_id, parent_id FROM issue_parents" catch _ => pure ()
  try db.exec "DROP TABLE IF EXISTS issue_parents" catch _ => pure ()
  -- v9: issue creator/deadline, and review comments.
  try db.exec "ALTER TABLE issues ADD COLUMN creator_id INTEGER REFERENCES actors(id) ON DELETE SET NULL" catch _ => pure ()
  try db.exec "ALTER TABLE issues ADD COLUMN deadline INTEGER" catch _ => pure ()
  try db.exec "ALTER TABLE comments ADD COLUMN review TEXT" catch _ => pure ()
  -- v11: an independent "done" flag on notifications (separate from "read").
  try db.exec "ALTER TABLE notifications ADD COLUMN done INTEGER NOT NULL DEFAULT 0" catch _ => pure ()
  -- v12: GitHub OAuth login, alongside Google.
  try db.exec "ALTER TABLE actors ADD COLUMN github_id TEXT" catch _ => pure ()
  -- v13: an issue's goal condition.
  try db.exec "ALTER TABLE issues ADD COLUMN goal TEXT NOT NULL DEFAULT ''" catch _ => pure ()
  -- v14: sorting the issue list by deadline. Created here rather than in `schemaSql` because the
  -- column it indexes is one of the `ALTER`s above.
  try db.exec "CREATE INDEX IF NOT EXISTS idx_issues_deadline ON issues(deadline, id)" catch _ => pure ()
  -- v15: Google sign-in became one OpenID Connect provider among others. Each linked Google account
  -- (`actors.google_sub`) becomes the identity (Google's issuer, sub), which is what an ID token
  -- from Google carries, so everyone who signed in with Google before keeps signing in as the same
  -- actor. The column is then cleared rather than dropped (SQLite cannot drop a UNIQUE column), so
  -- this copies each link once: an identity an administrator unlinks later is not resurrected by
  -- the next start. Fails harmlessly on a database created without the column.
  try db.exec "INSERT OR IGNORE INTO actor_identities (issuer, subject, actor_id, provider)
      SELECT 'https://accounts.google.com', google_sub, id, 'google' FROM actors
      WHERE google_sub IS NOT NULL AND google_sub != '';
    UPDATE actors SET google_sub = NULL WHERE google_sub IS NOT NULL" catch _ => pure ()
  -- v16: sign-ins under way are limited per client, so each records who started it.
  try db.exec "ALTER TABLE oidc_logins ADD COLUMN client TEXT NOT NULL DEFAULT ''" catch _ => pure ()
  try db.exec "CREATE INDEX IF NOT EXISTS idx_oidc_logins_client ON oidc_logins(client, provider)"
    catch _ => pure ()
  try db.exec "CREATE INDEX IF NOT EXISTS idx_oidc_logins_created ON oidc_logins(created_at)"
    catch _ => pure ()
  -- v17: file artifacts name only keys this server issued (`file_uploads`). The files attached
  -- before that are recorded against the issue they are attached to, so they keep their links.
  -- Once, on the upgrade: afterwards every `file` artifact names a key that is already recorded.
  if previous.any (·.version < 17) then
    try db.exec "INSERT OR IGNORE INTO file_uploads (store, object_key, issue_id)
        SELECT json_extract(payload, '$.store'), json_extract(payload, '$.key'), issue_id
        FROM artifacts WHERE kind = 'file'
          AND json_extract(payload, '$.store') IS NOT NULL AND json_extract(payload, '$.key') IS NOT NULL
        ORDER BY id" catch _ => pure ()
  let rows ← (← db query!"SELECT version FROM schema_version LIMIT 1" as VersionRow).toArray
  if rows.isEmpty then
    db exec!"INSERT INTO schema_version (version) VALUES ({schemaVersion})"
  else
    db exec!"UPDATE schema_version SET version = {schemaVersion}"

end Taxis.Db
