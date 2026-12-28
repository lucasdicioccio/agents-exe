# Spec: helper call modes (return, detached, tail call) and compaction

Status: Delivery 1 (detached helpers, mode (b)) and Delivery 2 (tail calls
and compaction, mode (c)) and Delivery 3 (the serve web UI, PR
https://github.com/lucasdicioccio/agents-exe/pull/668) are built: see §10
for what they do differently from the text below.
The proposal is from 2026-12-07, from an owner request in the project chat
(projectz feature 5a16253f). The code references were checked against `main`
at `ac9d00f`; functions are named rather than line numbers.

Reviewed by the owner on 2026-12-07 (project chat, PR #665): the questions of
§9 are decided. All recommendations were accepted except two: interrupts go
both ways between a parent and its detached child (question 5), and the
build is regrouped into three deliveries instead of nine phases (§8,
question 18). The build starts with Delivery 1.

## Goal

A call to a helper agent (`prompt_agent_<slug>`) has one behaviour today: the
helper runs, its final answer is the tool result, done. The owner asked for
the call to be *decorated* with one of three modes:

* **(a) `return`**: as today. The helper runs to its final answer, which is
  the tool result.
* **(b) `detached`**: the helper lives in a full session of its own, next to
  the parent's. The call returns at once. Both sides get tools to talk to
  each other over the session mailbox (the interrupt/mail mechanism of
  `todos/session-mailbox.md`), so there is a second discussion track running
  in parallel with the parent's own.
* **(c) `tail`**: a tail call. The call ends the current agent's loop and the
  session continues with the called agent, in a fresh context: the caller's
  conversation is cleared, the way tail-call optimisation replaces a stack
  frame instead of pushing one. This is also the base for **compaction**: a
  tail call of an agent into itself, carrying a summary.

Most of (b) exists in pieces (`spawn-session`, the mailbox, `wakeOn`); the
work is closing the gaps listed below and giving it one front door. (c) is
new, and small once it is stated as "same session, new frame".

## 1. Today's behaviour

### 1.1 Helper calls (mode (a))

`System.Agents.AgentTree.OneShotTool.turnAgentRuntimeIntoIOTool` registers
`prompt_agent_<slug>` with the arguments `what`, `bindings`, `with`, `as`.
It resolves the call's narrowing into a `SubagentNarrowing` and then:

* when the calling agent was built by the runner (`ctxRunSubagent` is set:
  agents-server, the TUI), calls the hook. `Host.Runner.serverRunSubagent`
  creates a real child session (`createSessionForNodeWith`, `smParent` set to
  the immediate caller, run mode `UntilBlocked`) and returns
  `(childSessionId, waiter)`. The tool emits `subcall.started`, runs the
  waiter (`waitForChild`: polls `awaitRun`, returns the last `LlmTurn`'s text,
  and calls `cancelRun` on the child if the wait is itself interrupted), then
  emits `subcall.completed` or `subcall.failed`;
* otherwise (`agents-exe run`, the `session` CLI, tests) runs the helper
  in-tool (`runSubAgentInTool`).

Under an async disposition (`toolCallPolicyConfig`, `RunAsync`) the same call
is a background tool call: the placeholder reports the child session id
(`ctxRecordChildSession`, `tcChildSessionId`), `send-to-tool-call` mails the
child, and the answer arrives as `ToolCallFinished` mail. It is still
call/return: one answer, and the child's run is over when it is given.

### 1.2 `spawn-session`

The System Toolbox capability `spawn-session`
(`SystemToolbox.Mail.spawnSession` -> `ctxSpawnSession`) starts a helper as a
session that outlives the call and returns its id:

* server and TUI: `Host.Runner.serverSpawnSession` -> `spawnSession` ->
  `createSessionAsWithParent`, durable, `smParent` set, `UntilBlocked`;
* `run`: `OneShot.oneShotSpawnSession`, a thread with an in-memory mailbox,
  resolved among the caller's direct helpers only, cancelled with the root
  (`cancelSpawnedSessions`).

### 1.3 Mail

`Session.Mailbox`: `Mailbox` (`mbSend`, `mbUnread`, cursor in the session),
`MailRouter`, `MailboxInfo` (`miParent`, `miMailScope`, `miInterruptScope`).
`send-message` (`SystemToolbox.Mail.sendMessageToSession`) checks the
sender's scope (`isWithinScope`), computes hops (`replyHops`, from
`in_reply_to` only) and posts an `AgentMessage`. The stepper reads mail at
the receive points R1 to R4 (`Session.Step.receiveMailForTurn`); `Interrupt`
priority detaches attached calls (R3a) or, with `interruptCompletions`,
cancels a completion (R4). `Control` mail (`Pause`, `Resume`, `CancelCalls`,
`CancelAllAttached`, `StopRun`) is handled by `Session.Step.applyControlMail`,
shared by `Host.Runner.runLoop` and `Session.Loop`. HTTP:
`POST /v1/sessions/:id/mail` (`Host.Runner.sendMail`).

### 1.4 Fork, the closest thing to (c)

`Host.Runner.forkSessionWithParams` copies a session (or a prefix) into a new
session id with `forkedFromSessionId`, optionally rebinding it to another
agent ("continue with another agent" in `documentation/agents-server.md`). It
keeps the turns, starts no run, and leaves the source untouched. There is no
compaction anywhere in the code.

### 1.5 Lifetime

`Host.Runner.deleteSession` deletes a session with its whole subtree, and is
refused (`RunInProgress`) while a run is active on any session of the tree or
on an ancestor. `cancelRun` stops one session's run and does not touch its
children; only `waitForChild` cancels a child, when the parent's call is
interrupted. `SessionMeta` (`SessionStore.hs`) is stored in columns
(`smAgent`, `smParent`, `smOwner`, `smStatus`, ...), on SQLite and Postgres;
the session body is JSON. The store keeps the latest version only
(`sbCompareAndStore`).

### 1.6 Clients

The TUI is a runner client: `TUI.Event.Conversation.handleSessionCreated`
adds a conversation for any `session.created` whose parent it shows, so a
spawned child already appears. The serve web UI
(`examples/agents-server/src/AgentsServer/UI.hs`) has no notion of lineage.

### 1.7 Gaps this design closes

| | Gap | Where |
|---|---|---|
| G1 | Agent mail does not start a run on an idle session on the server. `serverMailRouter` hands out the mailbox and `mbSend` only queues; `sendMail` wakes a *paused* session with `resumeOnAnyMail`, nothing else. The scheduling rule of `session-mailbox.md` §5 ("unread mail, no run, a status that accepts mail: runnable") holds in `run` (a loop parked at R2) but not on the server, where a run ends when the LLM is done (D11). A parent that finished its turn never hears its child. | `Host.Runner.sendMail`, `serverMailRouter` |
| G2 | `senderWakeKind` maps every `FromSession` to `peer`, which the default `wakeOn` excludes. Parent and child mail are never classified as such. | `Session.Types.senderWakeKind` |
| G3 | The default `mailScope` is `subtree` (self and descendants), so a child may not mail its parent unless its agent sets `mailScope: all`. | `SystemToolbox.Mail.isWithinScope` |
| G4 | A spawned child is not told who its parent is: its first message is a plain user message. | `Host.Runner.spawnSession` |
| G5 | Nothing tells the parent that a spawned child's run stopped, or what it answered. | `runLoop` |
| G6 | `spawn-session` ignores narrowing (`bindings`, `with`, `as`); only `serverRunSubagent` applies it. In `run` it also resolves direct helpers only. | `serverSpawnSession`, `oneShotSpawnSession` |
| G7 | A narrowed child is pinned in memory (`lsNarrowed`); after a restart it "runs un-narrowed" (comment on `serverRunSubagent`). Tolerable for a short call, not for a session meant to live. | `Host.Runner` |
| G8 | Nothing marks a child as call/return or detached, so no rule (reporting, cancellation, display) can depend on it. | `SessionMeta` |
| G9 | No way to replace a session's context in place. | (new) |

## 2. The decoration

Two places, with different jobs: the **agent file says what is allowed**, the
**call picks**.

**Allowed modes, on the reference.** `Base.ExtraAgentRef` gains `call-modes`
(kebab-case like `with` and `narrowable`), a non-empty list among `return`,
`detached`, `tail`. The first entry is the default mode.

```json
{ "extraAgents": [
    { "slug": "reviewer", "path": "reviewer.json",
      "call-modes": ["return", "detached"] },
    { "slug": "writer", "path": "writer.json",
      "call-modes": ["tail"] } ] }
```

Helpers found through `toolDirectory` have no reference object, so the agent
itself gets `helperCallModes` (same list), the default for every helper that
does not say otherwise. Absent everywhere: `["return"]`.

**The mode of one call.** When a helper allows more than one mode,
`prompt_agent_<slug>` gains an optional `mode` argument (an enum of the
allowed ones; absent means the default). When it allows exactly one, the tool
schema has no `mode` argument: an existing agent file produces exactly the
tool schema it produces today, and a helper declared `["tail"]` can only be
tail-called. The tool description says in one sentence what each allowed
mode does.

The mode is *not* a `toolCallPolicyConfig` disposition. A disposition says
how the runtime runs a call that still returns (`RunSync`, `RunAsync`,
`RunIsolated`, `Defer`); a mode says what the call *means*. They compose:
`return` under `RunAsync` is today's background helper call, unchanged.

| | result of the call | the helper's session | talks by |
|---|---|---|---|
| `return`, sync | the final answer | ends with the answer | nothing |
| `return`, `RunAsync` | placeholder, then `ToolCallFinished` mail | ends with the answer | `send-to-tool-call` while it runs |
| `detached` | the child's session id, at once | lives until stopped or deleted | mail both ways, any number of rounds |
| `tail` | none: the caller's context is gone | *is* the caller's session, continued | n/a |

## 3. Mode (a), `return`

Unchanged, in every front-end: same hook, same waiter, same events, same
in-tool fallback. Its child sessions are recorded with relation `call` (§7.1).

## 4. Mode (b), `detached`

### 4.1 The call

`prompt_agent_<slug> {"what": ..., "mode": "detached", ...}` resolves
narrowing exactly as mode (a) and calls the same `ctxRunSubagent` hook. The
hook already returns `(childSessionId, waiter)`, and the waiter is the only
thing that ties the child's life to the call: mode (b) **does not run the
waiter**. The tool returns at once:

```json
{ "mode": "detached", "session_id": "9c1e...", "agent": "reviewer",
  "status": "running",
  "note": "This helper runs alongside you. Its answers arrive as mail. Write to it with helpers {\"op\": \"send\"}." }
```

No `subcall.*` events (they are a started/completed pair around a return);
the child is announced by `session.created`, as today. The runner creates
it with relation `detached` (§7.1).

`spawn-session` stays as a capability and is re-implemented on this path, so
it gains narrowing and everything below (closes G6). In `run`, where there is
no runner hook, the path is `ctxSpawnSession`, extended to take the
`SubagentNarrowing` and to resolve helpers at any depth.

### 4.2 The child's first turn

The child's first user message is `what`, preceded by a fixed header (closes
G4):

```
[detached helper session 9c1e... of session 41aa... (agent "lead").
 Your final answers are sent to that session as mail: to reply to its mail, just
 answer. To write to it before you are done, or to ask it a question, use
 message_parent. It may write to you, and interrupt you, at any time.]
```

### 4.3 The tools each side gets

Following the `processes` precedent of `todos/bash-tools-v2.md` (one shared
tool, so helpers never multiply a session's tools), the mode brings its own
two tools. They are injected by the runtime, not listed in the agent file:

* **The child** (any session with relation `detached`) gets
  `message_parent {"text", "expects_reply"?, "interrupt"?}`. No address to
  get wrong. It is allowed whatever the child's `mailScope` and
  `interruptScope` say (closes G3): a detached child may always write to its
  direct parent, and may interrupt it, for instance to ask a question it
  cannot go on without.
* **The parent** (any agent with at least one helper allowing `detached`, or
  with `spawn-session`) gets `helpers`:

  | `op` | arguments | result |
  |---|---|---|
  | `list` | | its detached children: session id, agent, status, last activity, unread reports |
  | `send` | `session`, `text`, `expects_reply`?, `interrupt`? | a receipt and the child's status, as `send-message` |
  | `status` | `session` | status, turn count, the last answer's first lines |
  | `stop` | `session` | cancels the child's run (`cancelRun`); the session stays |

  `interrupt` follows the existing `interruptScope` (default `children`, so a
  parent may interrupt its detached child).

**Interrupts go both ways** (decided by the owner). A parent and its
detached child may each send the other `Interrupt` mail; what it does to the
recipient is the right-hand column of §4.4, the same in both directions. The
upward permission belongs to the pair, not to a scope: it holds only between
a detached child and its direct parent, and only through `message_parent`.
`interruptScope` keeps governing `send-message`, so a child still cannot
interrupt a grandparent or a sibling. Two things keep it from being abused:
an interrupt is mail, so it counts in the hop limit below and in the
mailbox bound; and a parent interrupted while it waits on attached tool
calls loses nothing, since those calls are detached and keep running (R3a).
The tool description tells the child to keep `interrupt` for what blocks
it.

Both are thin wrappers over `sendMessageToSession`, `mrList` and `cancelRun`
with the address and the permission fixed. `send-message`, `wait` and
`watch-session` keep working for agents that list them. `wait {"for":
"mail"}` is how a parent blocks for a helper's answer inside one run; an
agent with `helpers` gets `wait` too.

Hops: `helpers send` and `message_parent` set the envelope's hops to one more
than the highest hop count among the mail folded into the sender's current
run (0 after a user message), not only when `in_reply_to` is given. With
`maxMailHops` (16) this bounds a parent and a child that keep thanking each
other.

### 4.4 How mail reaches the other side

The envelope is always accepted and durable first; what differs is when the
recipient's model sees it. This table applies to both directions.

| the recipient is... | `Normal` mail | `Interrupt` mail |
|---|---|---|
| running, in an LLM completion | folded into the next user turn (R1) | the same, or the completion is cancelled and re-asked when the agent sets `interruptCompletions` (R4) |
| running, waiting on attached tool calls | with the calls' results | the calls are detached and the LLM is asked at once (R3a) |
| running, inside `wait` | `wait` returns `woken_by: mail` | the same |
| idle or ready, no run | **new: a run is started (`UntilBlocked`) when the sender's kind is in the recipient's `wakeOn`**; otherwise queued until something else starts a run | as `Normal` |
| paused | as today: woken only with `resumeOnAnyMail` and a matching `wakeOn` | as `Normal` |
| waiting on deferred calls (`waiting_external`) | queued; folded in when the calls complete | as `Normal` |
| failed | queued, never woken; the sender's receipt reports `failed` | as `Normal` |
| not in memory (evicted, or after a restart) | loaded on demand by `serverMailRouter`, then as idle | as `Normal` |
| run held by another process (Postgres) | durable row, picked up by `mbSync`, as today | as today |

Two fixes make the idle row true:

* **Classification (closes G2).** `senderWakeKind` gets the lineage: mail
  `FromSession s` is `parent` when `s` is the recipient's `smParent`, `child`
  when the recipient is `s`'s `smParent`, `peer` otherwise. The default
  `wakeOn` (`user`, `tool`, `parent`, `child`) then does the right thing with
  no configuration.
* **Waking (closes G1).** Accepting `AgentMessage` or a helper report (§4.5)
  for a session with no active run, on the server, starts a run under the
  rule above. One accepted envelope starts at most one run; a run folds in
  everything unread, so a burst of mail costs one completion. This is the
  scheduling rule `session-mailbox.md` §5 already states; it was built for
  `run` (a loop parked at R2) and for paused sessions only.

In the TUI and `run` nothing changes: a session's loop is parked at R2 and
wakes by itself.

### 4.5 Reporting back

Each time a `detached` session's run stops, the runner mails its parent
(closes G5). A new `MailBody`, `HelperReport SessionId SessionStatus (Maybe
Text)`, carries the child's status and, when the run ended on a final answer,
that answer (the last `LlmTurn`'s text, cut at 16 KiB with a line saying how
to read the rest). It renders like other mail:

```
[helper "reviewer" (session 9c1e...) stopped: idle]
The migration drops an index that report_daily depends on. Details: ...
```

So any existing agent can be used detached without knowing about mail: its
final answer of each run *is* its message to the parent, and the parent's
`helpers send` is its next user message. `message_parent` is only for
writing before the run ends. A run that stops `paused` or
`waiting_external` is not reported (`helpers list` shows it); a failed run is
reported with its detail. The report counts as `child` mail for `wakeOn`. A
parent whose mailbox is full does not get the report (traced); the answer
stays in the child's session.

A reference can turn this off with `"report": "none"` (default `"final"`).

### 4.6 Lifetime and cancellation

| event | a `call` child (mode (a)) | a `detached` child |
|---|---|---|
| the parent's call is interrupted or times out | cancelled (`waitForChild`), as today | n/a: there is no call |
| the parent's run ends normally | n/a | keeps running; its report wakes the parent |
| the parent's run is cancelled (`cancelRun`, the user stops it) | cancelled through the call | **keeps running** on the server and TUI; stopped with `helpers stop`, by the user, or by deleting |
| the parent is deleted | deleted with the subtree | deleted with the subtree; `deleteSession` gains `cancel_running`: when set, runs of `detached` descendants are cancelled first instead of refusing the delete |
| a detached child is deleted while its parent runs | n/a | allowed: the ancestor check of `deleteSession` exists because call children are written by the parent's calls, which is not true of a detached subtree |
| the process exits (`agents-exe run`) | dies with it | dies with it (`cancelSpawnedSessions`), as D11 says: a root that wants answers calls `wait` |
| the server restarts | recovered as today | recovered as today (`recoverOnStartup`); see narrowing below |
| the child is idle for a long time | n/a | its live state is evicted after `--live-session-ttl` and reloaded on the next mail |

Limits: at most `maxDetachedHelpers` live (not deleted) detached children per
parent session (default 8); the call fails with a clear error beyond that. A
detached child may itself start detached children; depth is bounded by the
existing call-stack depth.

**Narrowing across restarts (G7).** A detached child is long-lived, so
"resumes un-narrowed" becomes a widening that can sit unnoticed. For a
`detached` session the runner persists the non-secret part of the narrowing
with the session (resolved `with` values and bindings whose values are not
secret) and records that a secret part existed. After a restart or an
eviction it rebuilds the agent with the persisted part; when a secret part
is missing, the session **does not run**: it fails with `narrowing_lost`
and the parent gets a `HelperReport` saying so. Fail closed, never wider.

## 5. Mode (c), `tail`

### 5.1 Semantics: the same session, a new frame

A tail call replaces a frame and keeps the return address. For a session
the return address is its **id**: whoever waits on it (a client's
`awaitRun`, a parent's `waitForChild`, the user in the TUI), whoever mails it
(its detached helpers, watchers), its owner, its seal and token, its secret
parameters held in memory. So the session id stays, and what changes is
what is inside:

1. the turns so far are moved to an **archive session** (§5.4);
2. the session's turns are reset to one user turn, built from the call;
3. the session is rebound to the called agent (`smAgent`, tools, system
   prompt), with the call's narrowing;
4. the same run keeps going: no `run.stopped`, no `run.started`.

The called agent's final answer is then the session's answer, to whoever
was waiting. If the session was itself a mode (a) child, its caller receives
the tail-called agent's answer as the tool result, which is exactly what a
tail call is. A later user message goes to the called agent: the session
does not go back to the original one (that would be mode (a)).

### 5.2 Mechanism

`prompt_agent_<slug> {"what": ..., "mode": "tail"}`:

1. checks the restrictions (§5.5); on a failure the call returns an error
   and nothing else happens;
2. posts `Control (ContinueAs req)` to the session's own mailbox, where `req`
   is the serialisable part of the request: target slug (or `self`), the
   prompt, a reason (`tail-call`, `compaction`, `api`), and a reference to
   the call's narrowing, which stays in memory on the live session (it holds
   a node and possibly secret values);
3. returns `{"mode": "tail", "continued_as": "<slug>"}`, recorded as the
   call's result so that the archived conversation ends well-formed.

`applyControlMail` already runs at the top of every loop iteration, in both
loop drivers, under the session lock. On `ContinueAs` the driver performs
the swap (`Host.Runner.continueSession`, new):

1. write the archive, under an id derived from the session id and the
   control envelope's id, so writing it twice is harmless;
2. store the session with the new single turn, the new agent, and the mail
   cursor moved past the control envelope, in one `sbCompareAndStore`;
3. rebuild the live agent for the called node (`newAgent`, narrowing
   applied, pinned as `lsNarrowed`), keeping the mailbox; shut down the old
   async engine;
4. emit `session.continued` (§7.2) and go on stepping.

A crash between 1 and 2 leaves the control mail unread and the session
unchanged: the swap is redone on recovery. If the narrowing reference
cannot be resolved by then (the process restarted), the swap is not done:
the call's result becomes an error ("tail call lost after a restart, call
again") and the run continues in the old frame.

To check in the build: the step that executes the call must return to the
driver before the next completion. `runStepMSync` and `runStepMAsync` have an
inner loop; if a step can go on to a completion after its tool calls, it
needs the early return an interrupt already gets at R3a.

### 5.3 What is carried over

| | carried? |
|---|---|
| the conversation (turns) | **no**: archived, readable with `read-session` |
| the call's `what` | yes: it is the new first user message. It is the only thing the caller's model chooses to pass, like the arguments of a call |
| a header | yes, generated: `[continued from session <archive> (agent "lead", 42 turns). The earlier conversation is not in your context. Live helper sessions: 9c1e... (reviewer, running).]` |
| session id, owner, parent link, seal, session token | yes: same session |
| unread mail and the mail cursor | yes: same mailbox; mail in flight reaches the new frame |
| detached helpers | yes: they keep their parent; their reports reach the new frame, and the header lists them |
| service processes (`bash-tools-v2`) | yes: owned by the session id. The called agent manages them only if it has `processes` |
| session parameters | values whose names the called agent declares, secret ones included (they never left the live session); the call's `with` on top. The rest is dropped |
| the session's own declared tools (`smTools`) | yes, as a fork does; a name clash with the called agent's tools refuses the tail call |
| narrowings saved with `derive_agent` | only when the target is `self` |
| execution mode | yes |
| running background tool calls | no: see §5.5 |

There is no automatic summary in a plain tail call. Summarising is what
compaction adds (§6).

### 5.4 The archive

An ordinary stored session: the old turns, the old agent, relation
`archive`, `smParent` set to the live session (so it is found by a parent
query and deleted with it), and `forkedFromSessionId` pointing at the live
session. The live session's body gains `continuedFrom`, the newest archive's
id (an optional JSON field, so no migration); archives chain the same way,
which gives the whole history in order.

An archive is read-only: the runner refuses messages, mail, resumes and tail
calls on it (`409 archived`). To go back to an earlier state, **fork the
archive**: `forkSession` works on it as on any session and gives a normal,
runnable one. That is the undo for a tail call and for a compaction.

Archives are hidden from default listings (§7.1).

### 5.5 Restrictions

* The tail call must be the only tool call of its LLM turn. Otherwise it
  returns an error and the other calls run normally.
* The session must have no running background tool call. Otherwise the call
  returns an error naming them, unless it passes `"abandon_calls": true`, in
  which case they are cancelled: a result arriving in a context that never
  made the call helps nobody.
* The target is a helper whose reference allows `tail`, or `self` through
  compaction (§6). After the swap, the session's helpers are the called
  agent's own.
* A sealed session can be tail-called by its own agent (the call is the
  agent's, not a client's); the HTTP route below follows the seal rules.

### 5.6 The same operation for clients

`POST /v1/sessions/:id/continue {"agent"?, "prompt", "params"?}` (a
`ContinueSession` command in `Protocol`): on an idle session, the swap is
done at once and a run started; on a running one, the control mail is
posted and applied at the next step boundary. This is "continue with
another agent" in place, where forking at the head with a new agent does it
in a copy. Fork stays for branching.

## 6. Compaction, built on (c)

Compaction is a tail call of an agent into itself whose prompt is a summary.
Because it is (c), it keeps the session id, the mail, the helpers and the
parameters, and the full history stays in an archive that can be forked.

Three triggers:

1. **By the model.** A System Toolbox capability `compact`:
   `{"summary": "..."}`. The model writes what it needs to keep; the runtime
   does `ContinueAs self` with it. Subject to §5.5.
2. **By the runner, on a threshold.** An agent option:

   ```json
   { "compaction": { "trigger": { "contextBytes": 400000 },
                     "summarizer": "self",
                     "instructions": "Keep decisions, open tasks, file paths." } }
   ```

   At a step boundary where the next thing would be an LLM completion and no
   tool call is running, when the session is over the threshold
   (`sessionTotalBytes`, from the `StepByteUsage` each turn already
   carries), the runner:
   1. obtains a summary: `"summarizer": "<helper slug>"` is a mode (a) call
      of that helper with the rendered conversation; `"self"` is one
      completion of the current agent over its own turns plus the
      instructions, with no tools;
   2. does `ContinueAs self`, reason `compaction`. The new first turn is the
      header, the summary, and whatever was still unanswered at the head:
      the last user message verbatim, or the pending tool results as the
      summariser rendered them.

   A summary that fails or comes back empty cancels the compaction: the run
   goes on uncompacted, an event says so, and the next attempt waits until
   the session has grown by a tenth again.
3. **By the user.** `POST /v1/sessions/:id/continue {"compact": true}`, a
   key in the TUI, a button in the web UI: the same as 2, on demand.

A token threshold (from provider usage) can join `contextBytes` later; bytes
come first because they are already measured.

## 7. Events, listing, clients

### 7.1 `SessionMeta.relation`

A new stored column, `relation`, on SQLite and Postgres (closes G8): `call`,
`detached`, `archive`, or null for a root session and for rows that predate
it (a null with a parent reads as `call`). It appears in the session JSON
(`"relation": "detached"`). `SessionQuery` gains a relation filter;
`GET /v1/sessions` and `list-sessions` leave archives out unless
`include_archived` is set.

### 7.2 Events

* `session.created` carries the meta, so the relation with it. Enough for
  mode (b).
* `subcall.started`, `subcall.completed`, `subcall.failed`: mode (a) only,
  unchanged.
* New `session.continued`: `{session_id, archive, from_agent, to_agent,
  reason}`, on the session's feed and the owner-wide one. Followed by the
  usual `session.updated` with the new head turn.
* Helper reports and `message_parent` mail are in the turns (`userMail`), as
  all mail is.

### 7.3 TUI

* A detached child already gets a conversation (`handleSessionCreated`). It
  is tagged `detached`, stays in the list after the parent's turn ends, and
  the user can open it and type into it (that is `user` mail to the child).
* Archives get no conversation. A conversation that has some shows
  `continued xN` in its header, with a key to open an archive read-only.
* On `session.continued` the conversation's turns are reloaded and a
  separator line names the previous and the new agent.
* Keys: "continue with agent...", "compact" (§5.6, §6).

### 7.4 Serve web UI

Minimal, and a delivery of its own (§8): children indented under their parent in the
sidebar with a `detached` badge, a "history (N)" link listing a session's
archives, a separator on `session.continued`, a "compact" button.

### 7.5 `session-print`

Prints the `continuedFrom` link; `--with-archives` prints the chain, oldest
first.

### 7.6 Front-ends

| | (a) `return` | (b) `detached` | (c) `tail` |
|---|---|---|---|
| agents-server, TUI (runner) | as today | all of §4, durable | all of §5 |
| `agents-exe run`, MCP server | as today, in-tool | in memory, dies with the root, reports in memory | root session: `Session.Loop` handles `ContinueAs`; an in-tool nested helper: refused with a clear error (not planned, §8) |

## 8. What stays unchanged, and the build plan

Unchanged: agent files without the new keys behave and look exactly as today
(same tool schemas, same events); mode (a) in every front-end; the mailbox,
its bounds, scopes and hops; `send-message`, `wait`, `watch-session`,
`send-to-tool-call`; `toolCallPolicyConfig`; fork; `subcall.*` events;
`SessionStatus` (no new status: `archive` is a relation).

### Build plan: three deliveries

The owner asked for few, substantial deliveries rather than many small
increments. Each delivery below is one PR, a feature that is usable on its
own when it merges, with its documentation
(`documentation/agents-server.md`, `documentation/async-tool-calls.md`,
`documentation/OS-API.md`, CHANGELOG) and its tests in the same PR.

**Delivery 1: detached helpers, end to end (mode (b)).** Closes G1 to G8.

Ships:

* the mail fixes everything else stands on: lineage-aware `senderWakeKind`,
  and on the server a run started when agent mail reaches an idle session,
  under `wakeOn` (§4.4);
* the decoration: `call-modes`, `helperCallModes`, the `mode` argument (§2);
* `detached` on the runner hook without the waiter, the result JSON, the
  child's header, `maxDetachedHelpers` (§4.1, §4.2);
* the `relation` column on SQLite and Postgres, in the session JSON and as a
  listing filter (§7.1);
* `message_parent` and `helpers`, interrupts both ways, hops from the mail
  folded into the run (§4.3);
* `HelperReport` at run end and the `report` key (§4.5);
* lifetime: `cancel_running` on delete, deleting a detached child under a
  running parent, narrowing persisted and failing closed, for call children
  too (§4.6);
* `spawn-session` moved onto the same path;
* the TUI (the `detached` tag, reports and interrupts rendered) and
  `session-print`;
* `agents-exe run`: the same mode in memory, with narrowing and helpers at
  any depth.

Tested by:

* unit tests: `senderWakeKind` over lineages; the scope and interrupt
  permission of `message_parent` (parent yes; grandparent and sibling no);
  hops; the `call-modes` parser and the tool schema (unchanged when the list
  is `["return"]`); `HelperReport` rendering and its JSON round trip;
* runner tests with a scripted LLM, on SQLite and on Postgres where the
  suite has it: a parent calls a helper detached and ends its turn, the
  child's report wakes the idle parent, the parent answers with `helpers
  send`, the child wakes; an interrupt in each direction against a recipient
  that is in a completion, on attached calls, in `wait`, and idle; a parent's
  `cancelRun` leaves the child running; delete with and without
  `cancel_running`; the limit; a restart in the middle (recovery, narrowing
  restored, `narrowing_lost` when a secret part is gone); both migrations on
  a database from before;
* one end-to-end run against the local test agent (`localdev-agents/`): two
  real agents holding a short detached exchange through agents-server, and
  the same through `agents-exe run`.

**Delivery 2: tail calls and compaction (mode (c)).** Closes G9.

Ships:

* `ContinueAs` control mail, `Host.Runner.continueSession`, archives
  (relation `archive`, `continuedFrom`), `session.continued`, the
  restrictions (§5.1 to §5.5);
* `mode: "tail"` on `prompt_agent_<slug>`;
* `POST /v1/sessions/:id/continue`, the `ContinueSession` command, archives
  left out of default listings (§5.6, §7.1);
* compaction with its three triggers: the `compact` capability, the
  `compaction` agent option with a summariser, the user's request (§6);
* the TUI: turns reloaded with a separator on `session.continued`,
  `continued xN` and the read-only archive view, the "continue with
  agent..." and "compact" keys; `session-print --with-archives`;
* `agents-exe run`: tail calls and compaction of the root session
  (`Session.Loop`). A tail call from a helper that runs in-tool stays
  refused with a clear error; it is not planned, since such a helper runs as
  a real session wherever the runner is.

Tested by:

* unit tests: the parameter carry-over rule, the header, the restriction
  checks, the archive id being stable, the threshold arithmetic;
* runner tests with a scripted LLM: a tail call into another agent (the
  session id is unchanged, an `awaitRun` started before the call gets the
  called agent's answer, the archive holds the old turns and refuses a
  message); a mode (a) child that tail-calls and still returns to its
  caller; mail and a detached helper's report arriving across the swap; a
  crash between the archive write and the session write, then recovery; a
  tail call refused with a background call running, and accepted with
  `abandon_calls`; a fork of an archive running normally; compaction by
  each trigger, a failing summariser leaving the run untouched, the last
  user message kept verbatim;
* one end-to-end run against the local test agent: a long session compacted
  by the threshold, which then still answers a question about its early
  turns from the summary.

**Delivery 3: the serve web UI.** The one part that stands alone: other
code (`AgentsServer/UI.hs`), other tests, and nothing above waits for it.

Ships: children under their parent in the sidebar with a `detached` badge,
a "history (N)" link to a session's archives, a separator on
`session.continued`, "compact" and "continue with agent" buttons (§7.4).

Tested by: whatever the page script is tested with today, plus a manual
pass in a browser over a session with a detached helper and a compacted
one.

Delivery 2 needs from Delivery 1 only the `relation` column and the `mode`
argument, so it builds on top of it rather than beside it. Delivery 3 comes
after both.

## 9. Questions for the owner, as decided

Decided by the owner on 2026-12-07. Each answer is the one this spec
recommended, except 5 and 18.

1. **Where does the decoration live?** Decided: both. The reference (or
   `helperCallModes`) lists the allowed modes, the call's `mode` argument
   picks one, the first listed is the default, and the default list is
   `["return"]` so existing agents and their tool schemas do not change.
2. **Mode names.** Decided: `return`, `detached`, `tail`.
3. **Are the tools of mode (b) injected, or must the agent file list
   capabilities?** Decided: injected (`message_parent` for the child,
   `helpers` and `wait` for the parent), because the mode is unusable
   without them and the addresses are fixed. `send-message` stays for
   everything else.
4. **Does a detached child's final answer go to the parent by itself?**
   Decided: yes, a `HelperReport` at each run end, so any agent works
   detached without knowing about mail; `"report": "none"` turns it off.
5. **May a child interrupt its parent?** Decided: yes, both ways (the
   recommendation was no). A detached child may interrupt its direct parent
   through `message_parent`, for instance to ask it a question, which fits
   with question 4; the parent may interrupt its child. See §4.3.
6. **Does child mail start a run on an idle parent by default?**
   Decided: yes, it is what `wakeOn`'s default (`child` included)
   already says; it costs a completion per burst of mail, and an agent can
   remove `child` from `wakeOn`.
7. **The parent's run is cancelled: what of its detached children?**
   Decided: they keep running on the server and the TUI (they are
   sessions of their own; `helpers stop`, the user, or deletion stops them).
   In `run` they die with the process, as today.
8. **Deleting a parent whose detached children are running.** Decided:
   keep refusing by default, add `cancel_running` to cancel them first; the
   TUI and the web UI ask and then pass it.
9. **A narrowed detached child after a restart.** Decided: persist the
   non-secret narrowing; when a secret part is lost, the child fails with
   `narrowing_lost` instead of running wider. Call children, which run
   un-narrowed in that case today, fail closed too, in Delivery 1.
10. **Limits.** Decided: 8 live detached children per parent
    (`maxDetachedHelpers`), no time limit, budgets left to
    `todos/buckette-integration.md`.
11. **Mode (c): same session id, or a new linked session?** Decided: the
    same id, with the old turns moved to an archive. Everything that points
    at a session (waiters, mail, helpers, owner, token, secrets) keeps
    working, and a tail-called mode (a) child still returns to its caller.
    The alternative (end the session, start a linked one) makes every
    client follow a redirect.
12. **Mode (c): what is carried over?** Decided: only the call's `what`
    and a generated header pointing at the archive; parameters by name;
    nothing summarised automatically. Summaries belong to compaction.
13. **Mode (c) with background calls running.** Decided: refuse, unless
    the call passes `abandon_calls`, which cancels them.
14. **The archive.** Decided: a read-only child session (relation
    `archive`), hidden from default listings, deleted with its session, no
    retention rule of its own; forking it is the undo.
15. **Does the session ever go back to the original agent after a tail
    call?** Decided: no. Later user messages go to the called agent;
    going back is `POST .../continue` with the first agent, or a fork of the
    archive.
16. **Compaction trigger and summariser.** Decided: bytes first
    (`contextBytes`, already measured), tokens later; `summarizer` is `self`
    by default or a helper's slug; the last unanswered user message is kept
    verbatim; a failed summary cancels the compaction.
17. **`spawn-session`.** Decided: keep the capability, implemented on
    the mode (b) path, so it gains narrowing, the header and reports.
18. **Build order.** Decided: three deliveries instead of nine phases (the
    owner asked for few, substantial increments): detached helpers end to
    end, then tail calls with compaction, then the web UI. See §8.

## 10. As built

### Delivery 1

Built as §8 says (projectz feature 8fe2aa75), documented in
`documentation/agents-server.md` (Detached helpers). Where the build differs
from the text above, or had to decide something the text left open:

1. **Tool names.** The two tools are `io_helpers` and `io_message_parent` in
   a tool list, since every built-in tool carries the `io_` prefix
   (`io_prompt_agent_<slug>` does). The header and the call's note use those
   names.
2. **`wait` is an operation of `helpers`.** §4.3 says an agent with `helpers`
   gets `wait` too. System Toolbox capabilities are not tools of their own
   (they are values of one `system_info` tool's `capability` argument), so
   one cannot be injected alone: `helpers {"op": "wait", "timeout_seconds"?}`
   does the same thing (`wait {"for": "mail"}`).
3. **`tail`** is accepted in `call-modes` and refused when called, with a
   message naming Delivery 2.
4. **Reports carry hops too.** §4.3 gives the hop rule for `helpers send` and
   `message_parent` only. A report is the helper's answer to its parent's
   mail, so without hops on it a parent answering every report would never
   meet the limit. `runMailHops` applies to all three.
5. **Which mail wakes an idle session.** Mail from another session
   (`AgentMessage` sent `FromSession`) and `HelperReport`. `AgentMessage`
   posted by a user over `POST /v1/sessions/:id/mail`, and the mail a
   service process posts, keep the rule they had (a paused session only).
6. **Mail that arrives as a run ends.** A run that stops `idle` looks at its
   mailbox once more after releasing the session, and starts again when
   waking mail is unread: mail accepted after the run's last receive point
   would otherwise wait for the next message.
7. **`cancel_running`** is the delete mode `DeleteCancellingRuns` in the
   protocol (`?cancel_running=true` over HTTP). It cancels every run below
   the session, not only those of detached helpers (a detached helper's own
   call children run with it), and it does not report those stops to the
   session being deleted.
8. **A session a client creates under a parent** (`POST /v1/sessions` with
   `parent`, `Runner.spawnSession`) is recorded `detached`, with `report:
   none` and no header: it is a session of its own, and nothing asked for
   its answers.
9. **Storage.** Two columns, `relation` and `helper_call` (JSON: the
   non-secret bindings and `with` values, whether a secret part existed, the
   report mode), in one migration per database. A session whose narrowing
   has a secret part stays in memory as before (it is not evicted); one
   without is evicted and rebuilt from `helper_call`.
10. **A helper session's agent is found through its parent.** The runner
    used to look a session's agent up by slug among the host's root agents,
    so a message, a resume or a wake on a child whose agent is only a helper
    failed once its live state was gone. It is now resolved in the parent
    session's agent tree first.
11. **`helpers list`** gives session id, agent, status and unread reports;
    last activity is left to `helpers status` (status, turn count, start of
    the last answer).
12. **`agents-exe run`.** After each run the helper's thread waits for mail
    and runs again on it; `helpers stop` ends the thread for good, since
    there is no stored session to start again.
13. **Depth.** §4.6 says the depth of detached helpers starting detached
    helpers is bounded by the call-stack depth. Under the runner every
    session's agent is the root of its own call stack, so that bound does
    not apply (it does not apply to returning calls either). Only
    `maxDetachedHelpers` per session bounds the tree today. Left open.
14. **TUI.** The TUI has no delete action, so nothing there asks about
    `cancel_running`. The web UI is Delivery 3.
15. **Tests.** The interrupt tests cover a recipient inside `wait` and an
    idle one, in both directions, and the permission (parent yes,
    grandparent and sibling no). A recipient in a completion or on attached
    calls is covered by the mailbox's own R3a and R4 tests: the mail is
    ordinary `Interrupt` mail once it is accepted.

### Delivery 2

Built as §8 says (projectz feature 3f488af5), documented in
`documentation/agents-server.md` (Tail calls and compaction). Where the
build differs from the text above, or had to decide something the text left
open:

1. **The step returns to the driver (the check §5.2 asked for).** It does.
   `runStepMSync` and `runStepMAsync` each do one thing per call: a user turn
   (the tool calls run, the turn is added, the step returns) or one
   completion. Their inner `go` loops only to ask a completion again after an
   `Interrupt` cancelled it (R4). So the step that executes a tail call is
   back in `runLoop` (or `Session.Loop`) before any completion, and no early
   return was needed.
2. **The request carries an id, not the envelope's.** §5.2 derives the
   archive's id from the control envelope's id. `ContinueRequest` has its own
   `crId` (the tool gets it back and records it in its result), and the
   archive's id is a UUIDv5 of the session id and that id. Same property:
   writing the archive twice is harmless.
3. **Unread mail goes into the new first turn.** §5.2 moves the cursor "past
   the control envelope". A request can sit behind other unread mail, and a
   new frame's first step is a completion, not a receive point, so the swap
   reads everything unread and folds it into the first user turn: what a
   person, another session or a watch sent is rendered after the prompt, and
   what belonged to the old frame's tool calls is read past. The mail that
   was read at the same receive point as the tail call's own result (no model
   saw it) is carried the same way.
4. **`ContinueAs` requests are remembered per run.** `applyControlMail`
   leaves the cursor where it is when the unread batch mixes control and
   other mail, so a request could be seen twice. Both drivers keep the ids
   they acted on.
5. **A tail call lost after a restart.** Only a call whose narrowing has a
   part (bindings, `with`) is lost with the process (`crLive`): its recorded
   result is replaced by an error and the run goes on in the old frame, as
   §5.2 says. A call with no narrowing, a `compact` and a client's request
   are redone on recovery (the helper is found again by its slug).
6. **A client's continue is always control mail.** §5.6 says an idle session
   is swapped at once. It gets the control mail and a run, whose first act
   is the swap: one code path, and the same result. A client's request (and
   the runner's own compaction) is refused while tool calls run in the
   background, with a `compaction.skipped` event; there is no `abandon_calls`
   on the route.
7. **A compaction on request also runs.** After any swap the session's head
   is a user turn, which is not a state a message can be posted to, so the
   run goes on to a completion: for a compaction with nothing left to answer
   the first message ends with "Go on from this summary. If nothing is left
   to do, say so in one line.", and the model's one-line answer leaves the
   session idle.
8. **The summariser reads the conversation as text.** §6 says `"self"` is a
   completion "over its own turns". It is one completion with the agent's
   system prompt, no tools, and one user message: the instructions and the
   conversation rendered as text (tool results cut at 4000 characters). A
   helper summariser gets the same message. Sending the turns themselves
   with an empty tool list is refused by some providers, and a helper needs
   the text anyway. The pending tool results at the head are in that text,
   which is how "as the summariser rendered them" is met.
9. **The threshold.** `sessionTotalBytes` counts the system prompt and the
   tools once per user turn, so it grows faster than the context. A session
   of one turn is never compacted (a first message over the threshold would
   loop). After a failure the floor is the size it failed at plus a tenth; a
   successful swap clears it.
10. **Compaction keeps the agent as it is.** A session that continues with
    the agent it has is not rebuilt: its narrowing, its secret parameters and
    its async engine stay. Only a change of agent rebuilds (`newAgent`, the
    old mailbox kept, the old engine shut down).
11. **Finding the called agent again.** After a tail call a session's
    `smAgent` is a helper of the agent it had, which neither its parent nor
    the host may know. `agentNodeFor` now also looks in the tree of the agent
    the session's archive records (and an archive is resolved through the
    lineage of its live session). Without it a tail-called session could not
    run again after a restart or an eviction.
12. **A fork of an archive** takes the parent of the live session, not the
    session itself, and no relation: it stands where the session stood.
13. **Listing.** `SessionQuery` gains `sqHideArchives`, off in
    `allSessionsQuery` (the runtime uses it to find everything below a
    session, archives included) and on in what `GET /v1/sessions` and the
    TUI's History list ask, unless `include_archived` is set. A query that
    asks for `relation=archive` gets them either way. No `session.created`
    is emitted for an archive: `session.continued` names it.
14. **Errors.** `409 archived` (`SessionArchived`) and `422
    continue_refused` (`ContinueRefused`, e.g. no prompt); an unknown agent
    is `404 unknown_agent`. A second event, `compaction.skipped`, says a
    compaction or a continue was asked and not done.
15. **Sealed sessions.** A tail call is the agent's own, so the seal does
    not apply. The route is not among the few a session token may call.
16. **Parameters.** The session's values are kept when the called agent
    declares their names, and the call's `with` is laid over the built agent
    (as for any helper call), not written into the session's values. The
    message-scope values a run was started with are not carried into the new
    agent.
17. **TUI.** The separator is the status line (`──── tail call: @lead →
    @writer ────`) and the `[continued from session ...]` line that starts
    the new frame's first message; the conversation view has no line of its
    own between turns. `[continued xN]` counts the archives the TUI saw on
    `session.continued`; a session opened from History knows its newest
    archive only. "continue with agent..." takes the agent selected in the
    agent list and the editor's content, with no dialog.
18. **`agents-exe run`.** `runUntilBlockedWith` takes a `FrameSwitch`; the
    root's archives are stored with the session store (`conv.<id>.json`),
    which is where `session-print --with-archives` looks. The compaction
    triggers there are the model and the threshold. The MCP server and the
    `session` CLI do not install the hook: a tail call there is refused with
    the same clear error as an in-tool helper's.
19. **Tests.** As §8 lists, with a scripted LLM on SQLite
    (`test/TailCallTests.hs`), the route in `agents-server-tests`, the
    listing rule on Postgres. The crash is staged from its outcome (the
    archive written, the request unread, the session marked running) and
    then recovered by a fresh runner. The end-to-end run against the local
    test agent used the user's trigger and a client's continue: the threshold
    and a model's tail call need keys in an agent file, and the local agent
    file may not be copied; both are covered by the scripted tests.

### Delivery 3

Built as §8 says (projectz feature d6d61a2d), in `AgentsServer/UI.hs`, with
no change to the API. Documented in `documentation/agents-server.md`
(Finding your way around). Where the build differs from the text above, or
had to decide something the text left open:

1. **Children are fetched through their parent.** An authenticated caller's
   `GET /v1/sessions` has only the sessions it owns, and a helper's session
   has no owner. So after the plain listing the page asks
   `GET /v1/sessions?parent=<id>` for each session not already known as a
   child, then for what that found, three levels down: one request per
   top-level entry at each re-listing (at most 50, the listing's limit).
   Deeper helpers are not shown under their parent. A lineage query in one
   request would be an API change, left out of this delivery. An update for
   a session the list does not show re-lists once, not at each of its turns.
2. **Which children.** All of them, `call` children too (they were already
   in an unauthenticated listing), newest first under their parent; only
   `detached` ones carry a badge. Archives never appear in the sidebar.
3. **The separator is not only an event.** §7.4 says "a separator on
   `session.continued`". A session with `continuedFrom` always shows the
   line at the top of its conversation, with a link to the earlier turns,
   so it is there after a reload. The reason and the two agents (`api:
   @lead → @writer`) are on it only when the page saw the event, since the
   session JSON does not record them.
4. **Archives are a view, not a conversation.** "history (N)" replaces the
   conversation by the list, and an archive by its turns with a banner; the
   message box and the two buttons are hidden meanwhile, and the live
   session's events do not redraw over it. An archive's own line leads to
   the archive before it. *Fork from here* is on the archive (§5.4's undo);
   the page had no fork action before.
5. **"Continue with agent" has no dialog of its own.** As in the TUI (item
   17 of Delivery 2): the agent is the one chosen in the sidebar's list, so
   one of the server's agents and not a helper of the session's agent, and
   the prompt is the message box's text. The parameter inputs filled in for
   that agent are sent as `params`. It asks for a confirmation; "compact"
   does not (nothing is lost either way, but a continue changes who
   answers).
6. **`compaction.skipped`** is shown as a line in the conversation and kept
   across redraws until the next message or the next `session.continued`.
7. **No delete, so no `cancel_running` question.** §9 decision 8 has the web
   UI ask before deleting a parent whose detached helpers run. The page has
   no delete action (as the TUI, item 14 of Delivery 1), so nothing asks.
8. **Tests.** The page script is tested as it was: `uiPageTest` looks for
   what the page must contain, now with the lineage, archive, compact,
   continue and event handlers, and checks that the script's brackets
   balance. The browser pass was driven, not only manual: headless Firefox
   over WebDriver BiDi against a mock of the API that lists as an
   authenticated server does (roots only, children by `parent`), over a
   session with a detached helper (and a helper of that helper) and a
   compacted one, at 1200 and 390 pixels wide. The scripts are not in the
   repository (they need a browser and node); the PR lists what they
   checked.

## Related docs

`todos/session-mailbox.md` (mail, receive points, `wakeOn`, scopes, D10 to
D12), `todos/os-as-standalone-server.md` (sub-agents as sessions, the runner
protocol), `todos/async-tool-calls.md`, `todos/tool-partial-application.md`
(narrowing, fork with parameters), `todos/bash-tools-v2.md` (the `processes`
tool, processes owned by a session), `todos/buckette-integration.md`
(sub-agent budgets), `documentation/agents-server.md`.
