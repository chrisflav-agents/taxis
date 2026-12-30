# Changelog

Notable changes to taxis. Breaking changes are marked **BREAKING**.

## Unreleased

### Removed

- **BREAKING**: the shared-password sign-in. `POST /auth/password-login` is gone, the "Sign in with
  Password" button with it, and `/session` and `/health` no longer report `centralPasswordEnabled`.
  Sign-in goes through an OpenID Connect provider (`[[auth.oidc]]`) or GitHub (`[auth.github]`).
  A configuration that still sets `auth.password` or `ISSUES_CENTRAL_PASSWORD` keeps starting, with
  a deprecation warning, and the setting has no effect; a private instance whose only sign-in
  method was the password now refuses to start until another one is configured.
