import { useState, useEffect, useRef } from "react";
import type { Actor, Session } from "../types";
import { api } from "../api";
import { ActorName } from "./ActorName";
import { Modal } from "./Modal";

// Everything that belongs to *you* rather than to the work: your tokens, the admin screens if you
// have them, the API reference, and signing out. These used to sit in the main nav next to Issues
// and Graph, which put four destinations you visit occasionally in the same row as the three you
// move between constantly — and made the bar change width when you signed in.
function AccountMenu({ me, auth, onChange }: { me: Actor; auth: Session | null; onChange: () => void }) {
  const [open, setOpen] = useState(false);
  const ref = useRef<HTMLDivElement>(null);

  useEffect(() => {
    if (!open) return;
    const onDoc = (e: MouseEvent) => { if (ref.current && !ref.current.contains(e.target as Node)) setOpen(false); };
    const onKey = (e: KeyboardEvent) => { if (e.key === "Escape") setOpen(false); };
    document.addEventListener("mousedown", onDoc);
    document.addEventListener("keydown", onKey);
    return () => { document.removeEventListener("mousedown", onDoc); document.removeEventListener("keydown", onKey); };
  }, [open]);

  // Initials keep the control a fixed width whatever someone is called.
  const initials = me.displayName.split(/\s+/).filter(Boolean).slice(0, 2).map((w) => w[0]).join("").toUpperCase();

  return (
    <div className="account" ref={ref}>
      <button
        className="account-button"
        onClick={() => setOpen((o) => !o)}
        aria-haspopup="menu"
        aria-expanded={open}
        title={me.displayName}
      >
        <span className="avatar">{initials || "?"}</span>
      </button>
      {open && (
        <div className="account-menu" role="menu">
          <div className="account-name">
            <ActorName name={me.displayName} bot={me.bot} />
            <div className="faint small">{me.email}</div>
          </div>
          <a role="menuitem" href="#/tokens" onClick={() => setOpen(false)}>API tokens</a>
          {/* Linking another sign-in to this account: how an account that signs in with GitHub or
              the password gains an OpenID Connect identity, and so a way in once those are gone. */}
          {(auth?.oidcProviders ?? []).map((p) => (
            <a key={p.name} role="menuitem" href={api.oidcLoginUrl(p, true)}>Link {p.label} account</a>
          ))}
          {me.admin && <a role="menuitem" href="#/admin" onClick={() => setOpen(false)}>Admin</a>}
          <a role="menuitem" href="/docs" target="_blank" rel="noreferrer">API reference ↗</a>
          <button role="menuitem" onClick={() => { setOpen(false); api.logout().then(onChange); }}>Sign out</button>
        </div>
      )}
    </div>
  );
}

// Which sign-in methods exist is server configuration, and it arrives with the answer to "who is
// signed in" — the same request, because they are the same question about the same corner of the
// bar. This used to be a second request to `/health` on every page load.
// The sign-in buttons themselves, without the bar around them — the same set is offered in the top
// bar of an open instance and in the middle of the page of a private one, and two copies would
// drift the moment a fourth method is added.
function SignInButtons({ auth, onChange, primary }: {
  auth: Session | null; onChange: () => void; primary?: boolean;
}) {
  const [showPasswordForm, setShowPasswordForm] = useState(false);
  // On the full-page gate these buttons are the only thing to do, so the first one leads.
  const cls = (first: boolean) => (primary && first ? "primary" : undefined);
  const providers = auth?.oidcProviders ?? [];
  const github = !!auth?.githubEnabled;
  const password = !!auth?.centralPasswordEnabled;

  return (
    <>
      {providers.map((p, i) => (
        <a key={p.name} href={api.oidcLoginUrl(p)}><button className={cls(i === 0)}>Sign in with {p.label}</button></a>
      ))}
      {github && <a href={api.githubLoginUrl}><button className={cls(providers.length === 0)}>Sign in with GitHub</button></a>}
      {password && (
        <button className={cls(providers.length === 0 && !github)} onClick={() => setShowPasswordForm(true)}>
          Sign in with Password
        </button>
      )}
      {showPasswordForm && (
        <Modal title="Sign in with Password" onClose={() => setShowPasswordForm(false)}>
          <PasswordLoginForm
            onCancel={() => setShowPasswordForm(false)}
            onDone={() => { setShowPasswordForm(false); onChange(); }}
          />
        </Modal>
      )}
    </>
  );
}

export function LoginBar({ me, auth, onChange }: { me: Actor | null; auth: Session | null; onChange: () => void }) {
  if (me) return <AccountMenu me={me} auth={auth} onChange={onChange} />;
  return (
    <div className="row">
      <SignInButtons auth={auth} onChange={onChange} />
    </div>
  );
}

// What stands in for the whole application on a private instance you cannot read.
//
// The two states it covers are not the same problem and must not read as though they were. Signed
// out, signing in is the answer and the buttons are the page. Signed in without access, signing in
// again is precisely what will not help — the account is fine, it is simply not in the group that
// has access — so the page says who you are (an administrator needs to be told *which* account to
// add) and offers the way out of a wrong account rather than another way into the same one.
export function AccessGate({ auth, onChange }: { auth: Session; onChange: () => void }) {
  const me = auth.actor;
  return (
    <div className="panel" style={{ maxWidth: 460, margin: "10vh auto", textAlign: "center" }}>
      {me ? (
        <>
          <h2 style={{ marginTop: 0 }}>No access</h2>
          <p className="muted">
            This tracker is private, and your account has not been given access to it. An
            administrator can grant it by adding you to a group that has read access.
          </p>
          <p className="faint small">
            Signed in as <ActorName name={me.displayName} bot={me.bot} /> ({me.email})
          </p>
          <div className="row" style={{ justifyContent: "center" }}>
            <button onClick={() => api.logout().then(onChange)}>Sign out</button>
          </div>
        </>
      ) : (
        <>
          <h2 style={{ marginTop: 0 }}>This tracker is private</h2>
          <p className="muted">Sign in to continue.</p>
          <div className="row" style={{ justifyContent: "center" }}>
            <SignInButtons auth={auth} onChange={onChange} primary />
          </div>
        </>
      )}
    </div>
  );
}

function PasswordLoginForm({ onCancel, onDone }: { onCancel: () => void; onDone: () => void }) {
  const [email, setEmail] = useState("");
  const [password, setPassword] = useState("");

  const submit = () => api.passwordLogin(email, password).then(onDone).catch(e => alert(String(e)));

  return (
    <form onSubmit={e => { e.preventDefault(); submit(); }}>
      <div style={{ display: "flex", flexDirection: "column", gap: 12 }}>
        <input type="email" placeholder="Email" value={email} autoFocus
          onChange={e => setEmail(e.target.value)} />
        <input type="password" placeholder="Password" value={password}
          onChange={e => setPassword(e.target.value)} />
        <div className="row" style={{ justifyContent: "flex-end" }}>
          <button type="button" onClick={onCancel}>Cancel</button>
          <button type="submit" className="primary">Sign In</button>
        </div>
      </div>
    </form>
  );
}
