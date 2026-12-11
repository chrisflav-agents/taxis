import Taxis
open Std.Async Taxis Taxis.Server

/-- The path given by `--config <path>`, or an error if the flag is there without one. -/
private def configArg (args : List String) : Except String (Option System.FilePath) :=
  match args.dropWhile (· != "--config") with
  | [] => .ok none
  | [_] => .error "--config needs a path"
  | _ :: path :: _ => .ok (some path)

def serveMain (args : List String) : IO Unit := do
  let configPath ← match configArg args with
    | .error e => do IO.eprintln s!"[taxis] {e}"; IO.Process.exit 1
    | .ok (some p) => pure (some p)
    | .ok none => pure ((← IO.getEnv "ISSUES_CONFIG").map System.FilePath.mk)
  -- A configuration mistake is an operator's typo, not a crash: report it as one line and stop.
  let loaded ← try Config.load configPath catch e => do
    IO.eprintln s!"[taxis] configuration error: {e}"
    IO.Process.exit 1
  let source := loaded.path.map (·.toString) |>.getD "the configuration file"
  -- Not fatal: an unknown key is as often a setting from a newer version as it is a typo. It is
  -- still the only warning anyone gets before wondering why a setting had no effect.
  for key in loaded.unknown do
    IO.eprintln s!"[taxis] {source}: '{key}' is not a setting"
  let config := { loaded.config with
    verbose := loaded.config.verbose || args.contains "--verbose" || args.contains "-v" }
  -- Consumed here, then dropped: the file-store configuration carries store credentials, and
  -- after the stores are built (closures in the plugin registry) nothing else needs it — so the
  -- context that serves requests never holds a second plaintext copy.
  if let some storesConfig := config.fileStores then
    for err in ← Taxis.Plugins.configureFileStores storesConfig do
      IO.eprintln s!"[taxis] file store error: {err}"
    let stores ← Taxis.Plugins.allFileStores
    IO.println s!"[taxis] file stores: {if stores.isEmpty then "none configured" else ", ".intercalate (stores.toList.map (fun s => s!"{s.name} ({s.kind})"))}"
  let config := { config with fileStores := none }
  -- Republished after the settings `main` owns, so that the code reading `currentConfig` sees the
  -- same configuration the request handlers do.
  setCurrentConfig config
  let ctx ← AppContext.create config
  IO.println s!"[taxis] listening on http://{config.host}:{config.port} (db: {config.dbPath})"
  IO.println s!"[taxis] configuration: {loaded.path.map (·.toString) |>.getD "environment only (no configuration file)"}"
  IO.println s!"[taxis] base url: {config.publicBaseUrl}"
  if config.oidcProviders.isEmpty then
    IO.println "[taxis] openid connect: no providers configured (see [[auth.oidc]])"
  for p in config.oidcProviders do
    IO.println s!"[taxis] openid connect: {p.name} ({p.issuer}), redirect URI {config.publicBaseUrl}{p.callbackPath}"
    if p.legacyGoogle then
      IO.println "[taxis] [auth.google] is deprecated — it works as an OpenID Connect provider named \"google\"; see the README to move it to [[auth.oidc]]"
  IO.println s!"[taxis] github oauth: {if config.githubConfigured then s!"configured, redirect URI {config.publicBaseUrl}/auth/github/callback" else "NOT configured (set auth.github.clientId/clientSecret)"}"
  if config.centralPassword.isSome then
    IO.println "[taxis] password login: enabled"
  -- Said at boot, with the membership counted, because the failure this setting has is silent from
  -- the inside: an administrator is admitted by `mayReadGroups` whatever the groups hold, so the
  -- operator who just turned it on is exactly the person who cannot tell that the group is empty.
  if config.privateMode then
    if ctx.readGroupIds.isEmpty then
      IO.println "[taxis] private mode: on — every authenticated actor may read"
    else
      let described ← ctx.withDb fun db => ctx.readGroupIds.mapM fun gid => do
        let name := (← Db.getGroup db gid).map (·.name) |>.getD s!"#{gid.val}"
        pure s!"\"{name}\" ({← Db.groupMemberCount db gid} member(s))"
      IO.println s!"[taxis] private mode: on — read requires membership of {", ".intercalate described.toList} (administrators always)"
  -- Inert rather than wrong, and so exactly the kind of setting that is only noticed once someone
  -- who should not have been able to read the tracker has.
  if !config.privateMode && !config.readGroups.isEmpty then
    IO.eprintln "[taxis] auth.readGroups is set but auth.private is not — it has no effect while anyone may read"
  if config.devLogin then
    IO.println "[taxis] development login: ENABLED — do not run this in production"
    if config.privateMode then
      IO.println "[taxis] development login signs in as any address, which defeats auth.private — local use only"
  if config.verbose then
    IO.println "[taxis] verbose request logging enabled"
  (← IO.getStdout).flush
  Async.block do
    let server ← serve ctx
    server.waitShutdown

/-- `taxis serve [--config FILE] [-v]` (or no command at all) runs the server; `taxis <command>`
    with one of the client's commands (`issue`, `context`, `label`, `project`, `actor`, `whoami`,
    `config`, `help`) runs the command-line client against a server (`Taxis.Cli`). -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "serve" :: rest => serveMain rest; return 0
  | _ =>
    if Taxis.Cli.isClientInvocation args then Taxis.Cli.main args
    else serveMain args; return 0
