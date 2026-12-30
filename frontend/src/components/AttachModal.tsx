import { useEffect, useRef, useState } from "react";
import type { FieldSpec, FileStore, PluginKind, PublicActor } from "../types";
import { api } from "../api";
import { Modal } from "./Modal";
import { AutoTextarea } from "./AutoTextarea";
import { SearchableSelect } from "./SearchableSelect";
import { Markdown } from "./Markdown";
import { IssueRefMenu } from "./IssueRefMenu";
import { useIssueRefAutocomplete } from "../useIssueRefAutocomplete";

// The issue detail view's two dialogues, kept out of that view's own module so they are not in the
// bundle that renders the page. Nothing here is on the path to a first paint: every one of these is
// behind a button, and the chunk arrives while the dialogue is opening.

// PUT a file to a presigned URL, reporting progress. XMLHttpRequest rather than fetch because
// fetch has no upload-progress events. The URL is the bucket, not our API: no credentials, and
// only the headers the signature covers.
function putFile(url: string, headers: Record<string, string>, file: File, onProgress: (frac: number) => void): Promise<void> {
  return new Promise((resolve, reject) => {
    const xhr = new XMLHttpRequest();
    xhr.open("PUT", url);
    for (const [k, v] of Object.entries(headers)) xhr.setRequestHeader(k, v);
    xhr.upload.onprogress = (e) => { if (e.lengthComputable) onProgress(e.loaded / e.total); };
    xhr.onload = () => {
      if (xhr.status >= 200 && xhr.status < 300) resolve();
      else reject(new Error(`upload failed: HTTP ${xhr.status}`));
    };
    xhr.onerror = () => reject(new Error("upload failed: network error (is CORS configured on the bucket?)"));
    xhr.send(file);
  });
}

// Drop zone for the `file` artifact kind: pick a store, upload straight to it through a presigned
// URL, and hand the resulting object coordinates back so they land in the form fields below —
// which stay visible and editable, and are what actually gets attached.
function FileUpload({ issue, onUploaded, onError }: {
  issue?: number;
  onUploaded: (payload: { store: string; key: string; name: string; mime: string; size: number }) => void;
  onError: (msg: string) => void;
}) {
  // null: loading; "error": the list request failed (NOT the same as an empty list — claiming
  // "nothing is configured" on a flaky connection would send the operator debugging the wrong
  // thing); otherwise the configured stores.
  const [stores, setStores] = useState<FileStore[] | "error" | null>(null);
  const [store, setStore] = useState("");
  const [progress, setProgress] = useState<number | null>(null);
  const [over, setOver] = useState(false);
  const fileInput = useRef<HTMLInputElement>(null);

  const loadStores = () => {
    setStores(null);
    api.fileStores()
      .then((s) => { setStores(s); if (s.length > 0) setStore(s[0].name); })
      .catch(() => setStores("error"));
  };
  useEffect(loadStores, []);

  const upload = (file: File) => {
    if (!store || progress != null) return;
    const mime = file.type || "application/octet-stream";
    setProgress(0);
    api.uploadTarget(store, file.name, mime, issue)
      .then((target) =>
        putFile(target.url, target.headers, file, setProgress).then(() => {
          setProgress(null);
          onUploaded({ store: target.store, key: target.key, name: file.name, mime, size: file.size });
        }))
      .catch((e) => { setProgress(null); onError(String(e instanceof Error ? e.message : e)); });
  };

  if (stores === null) return null;
  if (stores === "error") {
    return (
      <p className="muted small">
        Couldn't load the file stores — <button type="button" className="ghost" onClick={loadStores}>retry</button>,
        or fill the fields in by hand.
      </p>
    );
  }
  if (stores.length === 0) {
    return <p className="muted small">No file store is configured on the server — fill the fields in by hand to link an already-hosted object.</p>;
  }
  return (
    <div>
      {stores.length > 1 && (
        <>
          <label>Upload to</label>
          <select value={store} onChange={(e) => setStore(e.target.value)}>
            {stores.map((s) => <option key={s.name} value={s.name}>{s.name}</option>)}
          </select>
        </>
      )}
      <div
        className={`drop-zone${over ? " drop-zone-over" : ""}`}
        onDragOver={(e) => { e.preventDefault(); setOver(true); }}
        onDragLeave={() => setOver(false)}
        onDrop={(e) => {
          e.preventDefault();
          setOver(false);
          const file = e.dataTransfer.files[0];
          if (file) upload(file);
        }}
      >
        {progress != null ? (
          <div style={{ width: "100%" }}>
            <div className="muted small">Uploading… {Math.round(progress * 100)}%</div>
            <div className="progress"><span style={{ width: `${progress * 100}%` }} /></div>
          </div>
        ) : (
          <>
            <span className="muted small">Drop a file here, or</span>
            <button type="button" className="ghost" onClick={() => fileInput.current?.click()}>Choose…</button>
            <input ref={fileInput} type="file" style={{ display: "none" }}
              onChange={(e) => { const f = e.target.files?.[0]; if (f) upload(f); e.target.value = ""; }} />
          </>
        )}
      </div>
    </div>
  );
}

// A `markdown` field: the source in a generously sized editor, with a preview that renders it
// through exactly the parser the page will use — same markdown, same KaTeX, same `#123` links. A
// plain `text` field is an opaque string and writing it blind costs nothing; a markdown field is
// prose that gets *displayed*, and writing it blind means finding out how it reads only after it
// is attached. The preview is also the honest place to discover that a `$…$` did not parse.
function MarkdownField({ value, placeholder, help, issue, onChange }: {
  value: string;
  placeholder: string;
  /** The field's own `help`, rendered here rather than by the caller so that it lands above the
      syntax hint instead of stacking a second grey line underneath it. */
  help: string | null;
  /** The issue the payload will hang off, so the preview resolves a `PR#123` against the same
      repository the attached artifact will. */
  issue?: number;
  onChange: (v: string) => void;
}) {
  const [preview, setPreview] = useState(false);
  const ac = useIssueRefAutocomplete<HTMLTextAreaElement>(value, onChange);

  return (
    <div className="md-field">
      <div className="segmented compact md-field-tabs">
        <button type="button" className={preview ? "" : "active"} onClick={() => setPreview(false)}>Write</button>
        <button type="button" className={preview ? "active" : ""} onClick={() => setPreview(true)}>Preview</button>
      </div>
      {preview ? (
        <div className="md-field-preview">
          {value.trim()
            ? <Markdown text={value} issue={issue} />
            : <span className="rail-empty">Nothing to preview yet.</span>}
        </div>
      ) : (
        <div className="issue-ref-field">
          <AutoTextarea
            ref={ac.elRef}
            value={value}
            placeholder={placeholder}
            style={{ minHeight: 200 }}
            onChange={ac.onChangeWrapped}
            onKeyDown={ac.onKeyDown}
          />
          <IssueRefMenu options={ac.options} onChoose={ac.choose} pos={ac.menuPos} menuRef={ac.menuRef} />
        </div>
      )}
      <div className="muted small">
        {help && <>{help}<br /></>}
        Markdown and LaTeX math (KaTeX, e.g. <code>$x^2$</code>) supported. Type <code>#</code> to link another
        issue, or write <code>PR#12</code> to link a pull request on this issue's repository.
      </div>
    </div>
  );
}

// Modal for attaching *or editing* an artifact or check. Renders a form derived from the selected
// kind's field schema (from /api/plugins) and assembles the payload — no raw JSON needed.
//
// Editing passes `existing`, which seeds the fields from the stored payload and fixes the kind: the
// kind is what selects the schema the payload is written against, so changing it would leave the
// values describing nothing. Swapping kind is a remove and an attach.
export function AttachModal({
  title, kinds, existing, issue, onClose, onSubmit, onDone,
}: {
  title: string;
  kinds: PluginKind[];
  /** `storedSecrets` names the secret fields that hold a value on the server: their values are
   *  never sent to the client, so the form leaves them as stored unless a new one is typed in. */
  existing?: { kind: string; value: unknown; storedSecrets?: string[] };
  /** The issue being attached to. Only a `markdown` field uses it, and only for its preview. */
  issue?: number;
  onClose: () => void;
  onSubmit: (kind: string, value: unknown) => Promise<unknown>;
  onDone: () => void;
}) {
  const [kind, setKind] = useState(existing?.kind ?? "");
  // Seeded from the stored payload so an edit starts from what is there rather than from blank —
  // the schema's field names are exactly the payload's keys.
  const [initial] = useState<Record<string, string | boolean>>(() => {
    if (!existing) return {};
    const stored = (existing.value ?? {}) as Record<string, unknown>;
    const seeded: Record<string, string | boolean> = {};
    for (const f of kinds.find((k) => k.kind === existing.kind)?.fields ?? []) {
      const v = stored[f.name];
      seeded[f.name] = f.type === "boolean" ? !!v : v == null ? "" : String(v);
    }
    return seeded;
  });
  const [values, setValues] = useState<Record<string, string | boolean>>(initial);
  const [err, setErr] = useState<string | null>(null);
  // Secret fields with a stored value the user asked to remove.
  const [cleared, setCleared] = useState<Record<string, boolean>>({});
  const stored = new Set(existing?.storedSecrets ?? []);

  const selected = kinds.find((k) => k.kind === kind);
  // The fields a stored secret is bound to that this edit changes: the server keeps the stored
  // value only while they are unchanged, so the secret must then be entered again.
  const changedBindings = (f: FieldSpec) =>
    (f.boundTo ?? []).filter((n) => String(values[n] ?? "").trim() !== String(initial[n] ?? "").trim());
  const labelOf = (n: string) => selected?.fields.find((x) => x.name === n)?.label ?? n;

  const chooseKind = (k: string) => {
    setKind(k);
    setErr(null);
    const kd = kinds.find((x) => x.kind === k);
    const init: Record<string, string | boolean> = {};
    kd?.fields.forEach((f) => { init[f.name] = f.type === "boolean" ? false : ""; });
    setValues(init);
  };
  const setField = (name: string, v: string | boolean) => setValues((prev) => ({ ...prev, [name]: v }));

  const submit = (e: React.FormEvent) => {
    e.preventDefault();
    if (!selected) { setErr("choose a kind"); return; }
    const payload: Record<string, unknown> = {};
    for (const f of selected.fields) {
      const raw = values[f.name];
      if (f.type === "boolean") { payload[f.name] = !!raw; continue; }
      const s = String(raw ?? "").trim();
      if (f.secret && s === "" && cleared[f.name]) { payload[f.name] = ""; continue; }
      if (s === "") {
        // A stored secret left blank is kept as it is: the server fills it back in — unless a field
        // it is bound to changed.
        if (f.secret && stored.has(f.name) && changedBindings(f).length > 0) {
          setErr(`${f.label} must be entered again because ${changedBindings(f).map(labelOf).join(", ")} changed`);
          return;
        }
        if (f.required && !(f.secret && stored.has(f.name))) { setErr(`${f.label} is required`); return; }
        continue;
      }
      if (f.type === "number") {
        const n = Number(s);
        if (Number.isNaN(n)) { setErr(`${f.label} must be a number`); return; }
        payload[f.name] = n;
      } else {
        payload[f.name] = s;
      }
    }
    onSubmit(kind, payload).then(onDone).catch((e2) => setErr(String(e2)));
  };

  return (
    <Modal title={title} onClose={onClose}>
      <form onSubmit={submit}>
        {err && <div className="error small">{err}</div>}
        <label>Kind</label>
        {existing ? (
          <>
            <div className="field-disabled">{existing.kind}</div>
            <div className="rail-empty" style={{ marginTop: 4 }}>
              The kind is fixed. To use a different one, remove this and add a new one.
            </div>
          </>
        ) : (
          <select value={kind} onChange={(e) => chooseKind(e.target.value)} required>
            <option value="" disabled>choose a kind…</option>
            {kinds.map((k) => <option key={k.kind} value={k.kind}>{k.kind}</option>)}
          </select>
        )}

        {selected && selected.fields.length === 0 && (
          <p className="muted small">No additional fields required.</p>
        )}
        {selected?.kind === "file" && !existing && (
          <FileUpload
            issue={issue}
            onUploaded={(p) => {
              setErr(null);
              setValues((prev) => ({ ...prev, store: p.store, key: p.key, name: p.name, mime: p.mime, size: String(p.size) }));
            }}
            onError={setErr}
          />
        )}
        {selected?.fields.map((f) => (
          <div key={f.name}>
            <label>{f.label}{f.required ? " *" : ""}</label>
            {f.type === "boolean" ? (
              <input type="checkbox" checked={!!values[f.name]} onChange={(e) => setField(f.name, e.target.checked)} />
            ) : f.type === "markdown" ? (
              <MarkdownField value={String(values[f.name] ?? "")} placeholder={f.placeholder ?? ""} help={f.help} issue={issue} onChange={(v) => setField(f.name, v)} />
            ) : f.type === "text" ? (
              <AutoTextarea value={String(values[f.name] ?? "")} placeholder={f.placeholder ?? ""} onChange={(e) => setField(f.name, e.target.value)} />
            ) : f.secret ? (
              <>
                <input type="password" autoComplete="off" value={String(values[f.name] ?? "")} disabled={!!cleared[f.name]}
                  placeholder={!stored.has(f.name) ? (f.placeholder ?? "")
                    : changedBindings(f).length > 0 ? `enter it again: ${changedBindings(f).map(labelOf).join(", ")} changed`
                    : "stored — leave blank to keep the existing value"}
                  onChange={(e) => setField(f.name, e.target.value)} />
                {stored.has(f.name) && (
                  <label className="muted small">
                    <input type="checkbox" checked={!!cleared[f.name]} onChange={(e) => setCleared((prev) => ({ ...prev, [f.name]: e.target.checked }))} />
                    {" "}remove the stored value
                  </label>
                )}
                {stored.has(f.name) && (f.boundTo ?? []).length > 0 && (
                  <div className="muted small">
                    The stored value is kept only while {(f.boundTo ?? []).map(labelOf).join(" and ")} stay
                    unchanged; changing {(f.boundTo ?? []).length > 1 ? "either" : "it"} needs it entered again.
                  </div>
                )}
              </>
            ) : (
              <input type={f.type === "number" ? "number" : "text"} value={String(values[f.name] ?? "")} placeholder={f.placeholder ?? ""} onChange={(e) => setField(f.name, e.target.value)} />
            )}
            {f.help && f.type !== "markdown" && <div className="muted small">{f.help}</div>}
          </div>
        ))}

        <div className="row" style={{ justifyContent: "flex-end", marginTop: 16 }}>
          <button type="button" onClick={onClose}>Cancel</button>
          <button className="primary" type="submit" disabled={!selected}>{existing ? "Save" : "Attach"}</button>
        </div>
      </form>
    </Modal>
  );
}

// Modal to ask a specific actor to review the issue — independent of assignment.
export function RequestReviewModal({
  issueId, actors, onClose, onDone,
}: {
  issueId: number;
  actors: PublicActor[];
  onClose: () => void;
  onDone: () => void;
}) {
  const [actorId, setActorId] = useState<number | null>(null);
  const [err, setErr] = useState<string | null>(null);

  const submit = (e: React.FormEvent) => {
    e.preventDefault();
    if (actorId == null) { setErr("Choose who should review this."); return; }
    api.requestReview(issueId, actorId).then(onDone).catch((e2) => setErr(String(e2)));
  };

  return (
    <Modal title="Request review" onClose={onClose}>
      <form onSubmit={submit}>
        {err && <div className="error small">{err}</div>}
        <label>Reviewer</label>
        <SearchableSelect
          options={actors.map((a) => ({ value: a.id, label: a.displayName }))}
          value={actorId}
          onChange={setActorId}
          allowNone={false}
          placeholder="Choose an actor…"
        />
        <div className="row" style={{ justifyContent: "flex-end", marginTop: 16 }}>
          <button type="button" onClick={onClose}>Cancel</button>
          <button className="primary" type="submit" disabled={actorId == null}>Request</button>
        </div>
      </form>
    </Modal>
  );
}
