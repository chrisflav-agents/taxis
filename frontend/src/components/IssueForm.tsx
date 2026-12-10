import { useEffect, useRef, useState } from "react";
import { LockIcon, LockedMark } from "./Icon";
import type { Actor, Group, Issue, Label, PublicActor } from "../types";
import { api, paths } from "../api";
import { EMPTY, REFERENCE_MAX_AGE, useResource } from "../cache";
import { isOpHeld, isQueuedLocally } from "../offline";
import { MultiSelect } from "./MultiSelect";
import { IssueMultiPicker, IssueSelectPicker } from "./IssuePicker";
import { AutoTextarea } from "./AutoTextarea";
import { DeadlinePresets } from "./DeadlinePresets";
import { localInputToUnix, unixToLocalInput } from "../datetime";
import { useIssueRefAutocomplete } from "../useIssueRefAutocomplete";
import { IssueRefMenu } from "./IssueRefMenu";

// Shared create/edit form. Pass `issueId` to edit an existing issue. When `embedded` is set the
// form drops its page chrome (heading + panel) so it can live inside a modal, and uses the
// `onDone`/`onCancel` callbacks instead of hash navigation. `initialParent` pre-selects a parent
// for new child issues; it counts as the baseline, not as user input, for `onDirtyChange`.
export function IssueForm({
  issueId,
  me,
  embedded = false,
  initialParent = null,
  onDone,
  onCancel,
  onDirtyChange,
}: {
  issueId?: number;
  me: Actor | null;
  embedded?: boolean;
  initialParent?: number | null;
  onDone?: (issueId: number) => void;
  onCancel?: () => void;
  onDirtyChange?: (dirty: boolean) => void;
}) {
  const editing = issueId != null;
  const [title, setTitle] = useState("");
  const [description, setDescription] = useState("");
  const [goal, setGoal] = useState("");
  const [labels, setLabels] = useState<number[]>([]);
  const [parent, setParent] = useState<number | null>(initialParent);
  const [dependencies, setDependencies] = useState<number[]>([]);
  const [assignees, setAssignees] = useState<number[]>([]);
  const [visibility, setVisibility] = useState<number[]>([]);
  const [deadline, setDeadline] = useState("");
  const [locked, setLocked] = useState(false);
  const allLabels = useResource<Label[]>(paths.labels, api.listLabels, REFERENCE_MAX_AGE).data ?? EMPTY;
  const allActors = useResource<PublicActor[]>(paths.actors, api.listActors, REFERENCE_MAX_AGE).data ?? EMPTY;
  const allGroups = useResource<Group[]>(paths.groups, api.listGroups, REFERENCE_MAX_AGE).data ?? EMPTY;
  const [error, setError] = useState<string | null>(null);
  const [loaded, setLoaded] = useState(!editing);
  // Set when a creation went to the offline queue instead of to the server, which is neither a
  // success to navigate away from nor an error to correct. "held" is the narrower case where the
  // connection dropped mid-request and nobody can say whether the server got it.
  const [queuedOffline, setQueuedOffline] = useState<null | "queued" | "held">(null);

  // What counts as "unmodified" for onDirtyChange: the loaded issue when editing, or blank fields
  // (with the pre-selected parent) when creating — a pre-filled parent alone isn't user input.
  const baseline = useRef({
    title: "", description: "", goal: "", parent: initialParent, deadline: "",
    labels: [] as number[], dependencies: [] as number[], assignees: [] as number[], visibility: [] as number[],
  });

  useEffect(() => {
    if (editing) {
      api
        .getIssue(issueId!)
        .then((d) => {
          setTitle(d.issue.title);
          setDescription(d.issue.description ?? "");
          setGoal(d.issue.goal ?? "");
          setLabels(d.issue.labels);
          setParent(d.issue.parent);
          setDependencies(d.issue.dependencies);
          setAssignees(d.issue.assignees);
          setVisibility(d.issue.visibility);
          setDeadline(unixToLocalInput(d.issue.deadline));
          setLocked(d.issue.locked);
          baseline.current = {
            title: d.issue.title, description: d.issue.description ?? "", goal: d.issue.goal ?? "", parent: d.issue.parent,
            deadline: unixToLocalInput(d.issue.deadline),
            labels: d.issue.labels, dependencies: d.issue.dependencies, assignees: d.issue.assignees, visibility: d.issue.visibility,
          };
          setLoaded(true);
        })
        .catch((e) => setError(String(e)));
    }
  }, [issueId]);

  useEffect(() => {
    if (!onDirtyChange) return;
    const b = baseline.current;
    const sameSet = (a: number[], c: number[]) =>
      a.length === c.length && [...a].sort((x, y) => x - y).every((v, i) => v === [...c].sort((x, y) => x - y)[i]);
    onDirtyChange(
      title !== b.title || description !== b.description || goal !== b.goal || parent !== b.parent
        || deadline !== b.deadline
        || !sameSet(labels, b.labels) || !sameSet(dependencies, b.dependencies)
        || !sameSet(assignees, b.assignees) || !sameSet(visibility, b.visibility),
    );
  }, [title, description, goal, labels, parent, dependencies, assignees, visibility, deadline, loaded]);

  const submit = (e: React.FormEvent) => {
    e.preventDefault();
    // When locked, don't send frozen fields at all, so the backend never rejects a no-op change.
    const body = locked
      ? { labels, assignees, visibility }
      : { title, description, goal, labels, parent, dependencies, assignees, visibility, deadline: localInputToUnix(deadline) };
    const p = editing
      ? api.updateIssue(issueId!, body)
      : api.createIssue(body as Partial<Issue>);
    p.then((i) => {
      // A creation that only reached the offline queue has no id — the server has not seen it and
      // will not until the connection returns, so there is no issue page to go to. The form says
      // so and steps back to where it was opened from; the top bar carries the pending count from
      // there. (Which is also why nothing draws an optimistic row for it: an issue you cannot open
      // is not an issue, and giving it a stand-in id that other queued writes could refer to is a
      // whole identity-remapping problem this deliberately does not have.)
      if (!editing && isQueuedLocally(i)) {
        setQueuedOffline(isOpHeld(i.opId) ? "held" : "queued");
        // `onDone` is deliberately *not* called. It means "here is the issue you just made", and
        // its callers navigate to it — passing a stand-in id sent the reader to `#/issues/-1`, a
        // page for an issue that does not exist. Nor is there anything to close: an embedded form
        // that vanished would take the notice below with it, leaving a creation that queued
        // silently. So the form stays, says what happened, and the reader dismisses it.
        onDirtyChange?.(false);
        return;
      }
      const id = editing ? issueId! : (i as Issue).id;
      if (onDone) onDone(id);
      else window.location.hash = `#/issues/${id}`;
    }).catch((e2) => setError(String(e2)));
  };

  const cancel = () => {
    if (onCancel) onCancel();
    else window.location.hash = editing ? `#/issues/${issueId}` : "#/issues";
  };

  if (!loaded) return <div className="muted">Loading…</div>;

  const labelOpts = allLabels.map((l) => ({ value: l.id, label: l.name }));
  const actorOpts = allActors.map((a) => ({ value: a.id, label: a.displayName }));
  // An issue cannot be its own parent or its own dependency.
  const notSelf = (other: number) => other === issueId;
  // A user may only restrict visibility to groups they belong to (admins: any group).
  const visibleGroups = me?.admin ? allGroups : allGroups.filter((g) => me?.groups.includes(g.id));

  // "#123" issue-reference autocomplete for the title, description and goal fields.
  const titleAc = useIssueRefAutocomplete<HTMLInputElement>(title, setTitle);
  const descAc = useIssueRefAutocomplete<HTMLTextAreaElement>(description, setDescription);
  const goalAc = useIssueRefAutocomplete<HTMLTextAreaElement>(goal, setGoal);

  return (
    <form className={embedded ? "" : "panel"} onSubmit={submit} style={embedded ? undefined : { maxWidth: 680 }}>
      {!embedded && <h2>{editing ? `Edit issue #${issueId}` : "New issue"} {locked && <LockedMark />}</h2>}
      {error && <div className="error">{error}</div>}
      {queuedOffline === "queued" && (
        <div className="panel small notice">
          <span>
            No connection to the server. This issue is stored on this device and will be created
            when the connection returns — it has no number until then, so there is no page for it
            yet. The top bar counts what is still waiting.
          </span>
        </div>
      )}
      {queuedOffline === "held" && (
        <div className="panel small notice">
          <span>
            The connection dropped while this was being sent, so there is no way to tell from here
            whether the server received it. It is stored on this device rather than sent again,
            which could file it twice. The top bar offers to send it or to discard it.
          </span>
        </div>
      )}
      {!me && <div className="panel error">You must sign in to create or edit issues.</div>}
      {locked && (
        <div className="panel small notice">
          <LockIcon size={14} />
          <span>
            This issue is locked. Title, description, goal, and dependencies are frozen — unlock it
            from the issue page to change them. Labels and assignees can still be edited.
          </span>
        </div>
      )}
      <label>Title</label>
      <div className="issue-ref-field">
        <input
          ref={titleAc.elRef}
          value={title}
          onChange={titleAc.onChangeWrapped}
          onKeyDown={titleAc.onKeyDown}
          required
          autoFocus
          disabled={locked}
        />
        <IssueRefMenu options={titleAc.options} onChoose={titleAc.choose} pos={titleAc.menuPos} menuRef={titleAc.menuRef} />
      </div>
      <label>Description</label>
      <div className="issue-ref-field">
        <AutoTextarea
          ref={descAc.elRef}
          value={description}
          onChange={descAc.onChangeWrapped}
          onKeyDown={descAc.onKeyDown}
          disabled={locked}
        />
        <IssueRefMenu options={descAc.options} onChoose={descAc.choose} pos={descAc.menuPos} menuRef={descAc.menuRef} />
      </div>
      <div className="muted small">
        Markdown and LaTeX math (KaTeX, e.g. <code>$x^2$</code>) supported. Type <code>#</code> to link another
        issue, or write <code>PR#12</code> to link a pull request on the issue's repository.
      </div>
      <label>Goal</label>
      <div className="issue-ref-field">
        <AutoTextarea
          ref={goalAc.elRef}
          value={goal}
          onChange={goalAc.onChangeWrapped}
          onKeyDown={goalAc.onKeyDown}
          disabled={locked}
        />
        <IssueRefMenu options={goalAc.options} onChoose={goalAc.choose} pos={goalAc.menuPos} menuRef={goalAc.menuRef} />
      </div>
      <div className="muted small">
        A short condition that must be fulfilled to complete this issue.
      </div>
      <label>Labels</label>
      <MultiSelect options={labelOpts} selected={labels} onChange={setLabels} placeholder="Add labels…" />
      <label>Parent (containing issue)</label>
      {locked ? (
        <div className="row field-disabled">{parent != null ? <span className="chip">#{parent}</span> : <span className="muted small">none</span>}</div>
      ) : (
        <IssueSelectPicker value={parent} onChange={setParent} exclude={notSelf} />
      )}
      <label>Depends on (dependencies)</label>
      {locked ? (
        <div className="row field-disabled">{dependencies.length ? dependencies.map((p) => <span key={p} className="chip">#{p}</span>) : <span className="muted small">none</span>}</div>
      ) : (
        <IssueMultiPicker selected={dependencies} onChange={setDependencies} placeholder="Select dependencies…" exclude={notSelf} />
      )}
      <label>Assignees</label>
      <MultiSelect options={actorOpts} selected={assignees} onChange={setAssignees} placeholder="Assign actors…" />
      <label>Deadline</label>
      <input type="datetime-local" value={deadline} onChange={(e) => setDeadline(e.target.value)} />
      <DeadlinePresets onPick={setDeadline} />
      <label>Visible to groups (empty = public)</label>
      <MultiSelect
        options={visibleGroups.map((g) => ({ value: g.id, label: g.name }))}
        selected={visibility}
        onChange={setVisibility}
        placeholder="Everyone (public)"
      />
      <div className="row" style={{ marginTop: 16, justifyContent: embedded ? "flex-end" : "flex-start" }}>
        <button type="button" onClick={cancel}>Cancel</button>
        <button className="primary" type="submit">{editing ? "Save" : "Create"}</button>
      </div>
    </form>
  );
}
