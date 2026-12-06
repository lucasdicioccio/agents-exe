# agq — Agent Queue

> **Status: frozen as a tracker.** The SQLite queue, the GitHub issue import and the tag locks are in maintenance mode: no new features, bug fixes only when something breaks. New work goes through the [projectz task source](#projectz-task-source): projectz is the queue, and agq only runs an agent on a task (worktree, hooks, session storage, PR).

A standalone Haskell binary that schedules and runs agentic tasks with DAG dependency enforcement, tag-based locking, and GitHub issue integration.

- Tasks declare dependencies by **name**; `agq` only schedules a task once all its deps are `done`.
- Tasks carry **tags**; `agq` holds an exclusive lock on each tag while a task runs — other tasks sharing any tag are held back.
- Both local and GitHub-sourced tasks live in the same SQLite database with the same lifecycle.

![State machine](docs/state-machine01.png)

---

## Installation

```bash
# from the agents-exe repo root
cabal build agq
cabal install agq   # puts agq on PATH via ~/.cabal/bin
```

---

## Configuration — `agq.json`

`agq` looks for `./agq.json` by default (override with `-c path/to/agq.json`).

```json
{
  "queueDb":          "tasks/agq.db",
  "taskDir":          "tasks",
  "sessionsDir":      "tasks-sessions",
  "baseBranch":       "main",
  "githubUsername":   "lucasdicioccio",
  "pollSeconds":      30,
  "lockStaleSeconds": 7200,
  "defaultTries":        3,
  "agentAttempts":       1,
  "hookTimeoutSeconds":  300,
  "projects": {
    "root":      ".",
    "architect": "."
  },
  "agents": {
    "default":   "tasks-agents/kimi-agent-oneshot.json",
    "architect": "tasks-agents/kimi-architect.json"
  },
  "hooks": {
    "default": "git-agent-task.sh"
  },
  "labels": {
    "labelToBeTaken":    "agq/to-be-taken",
    "labelTaken":        "agq/taken",
    "labelWait":         "agq/wait",
    "labelAgentPr":      "agq/agent-pr",
    "labelDoneInBranch": "agq/done-in-branch"
  }
}
```

| Field | Meaning |
|-------|---------|
| `queueDb` | Path to the SQLite database file |
| `taskDir` | Directory where instruction `.md` files live |
| `sessionsDir` | Directory where session and error files are written (inside the worktree) |
| `baseBranch` | Fallback git branch when `git symbolic-ref` cannot detect the remote default |
| `githubUsername` | Only issues from this author are imported by `pull` |
| `pollSeconds` | How long `process --loop` sleeps between polls when the queue is empty |
| `lockStaleSeconds` | Locks older than this (seconds) are released by `recover` |
| `defaultTries` | Default `tries_remaining` for tasks imported via `pull` |
| `agentAttempts` | Max `agents-exe` invocations per task try (each resumes the same session file) |
| `hookTimeoutSeconds` | Max seconds any hook phase (`prepare`, `static-check`, `check`) may run before it is cancelled; the task continues without it |
| `projects` | Maps a label → relative path inside the worktree |
| `agents` | Maps a label → agent config file path |
| `hooks` | Maps a label → hook script path (relative to the project dir inside the worktree); falls back to `"default"`; omit to run no hook. The same script is invoked at three points with different first arguments: `prepare`, `static-check`, and `check` — see [Hook lifecycle](#hook-lifecycle) |
| `labels.labelToBeTaken` | GitHub label meaning "ready to pick up" |
| `labels.labelTaken` | GitHub label applied after an issue is imported |
| `labels.labelWait` | GitHub label meaning "blocked on dependencies" |
| `labels.labelAgentPr` | GitHub label applied to PRs created by the agent |
| `labels.labelDoneInBranch` | GitHub label added to issues closed by a PR merged into a feature branch (see [Feature-branch DAG](#feature-branch-dag)) |

---

## Commands

### `agq init`

Creates `taskDir`, `sessionsDir`, and the SQLite database with its full schema.
Also verifies that `.gitignore` contains entries for the verbose agent log files
(`agents-logfile`, `logs.json`, `conv.*.json`), adding any that are missing so
that `git add -A` inside a worktree never accidentally commits them.

Safe to run multiple times (all DDL uses `CREATE … IF NOT EXISTS`).

```bash
agq init
```

---

### `agq init-labels`

Creates (or updates) all GitHub labels defined in the config: the five workflow
labels (`agq/to-be-taken`, `agq/taken`, `agq/wait`, `agq/agent-pr`,
`agq/done-in-branch`) and one label per project key. Uses
`gh label create --force` so it is idempotent.

```bash
agq init-labels
```

---

### `agq add <LABEL> <NAME> [--dep NAME]… [--tag TAG]… [--tries N]`

Adds a local task to the queue.

- Creates `tasks/<NAME>.md` if it doesn't exist, then opens `$EDITOR` when the file is empty.
- `LABEL` must match a key in the `projects` map (determines which agent config and project directory are used).
- `--dep` may be repeated; each value is the name of another task that must be `done` first.
- `--tag` may be repeated; tasks sharing a tag cannot run concurrently. The label is always added as a tag automatically.
- `--tries N` sets how many execution attempts are allowed (default: `defaultTries` from config).
- The base branch is detected automatically from `git symbolic-ref refs/remotes/origin/HEAD`.

```bash
agq add root feat-auth
agq add root feat-api --dep feat-auth
agq add root feat-tests --dep feat-auth --dep feat-api --tag slow --tries 2
```

---

### `agq pull`

Imports GitHub issues into the queue. Only issues that:
- carry the `agq/to-be-taken` label, **and**
- were authored by `githubUsername`, **and**
- carry at least one label matching a key in `projects`

are imported. Each issue is verified to actually have the `agq/to-be-taken` label
in its own label list (not just matched by the `gh` query), guarding against
edge cases where the `gh` CLI returns unexpected results.

For each qualifying issue:
1. Downloads the title and body into `tasks/gh-<N>.md` (skipped if already populated).
2. Parses `Base-branch:`, `Final:`, and `Tries:` metadata headers from the issue body.
3. Parses `Depends-on: #N, #M` to wire up task dependencies.
4. Inserts the task with `INSERT OR IGNORE` (idempotent — re-running `pull` is safe).
5. Moves the issue label from `agq/to-be-taken` → `agq/taken`.

**Metadata headers** (anywhere in the issue body):

```
Base-branch: feat/my-feature
Final: true
Depends-on: #42, #43
Tries: 2
```

---

### `agq promote`

Checks all issues labelled `agq/wait`. For each one, resolves the `Depends-on:`
refs (via `gh issue view` / `gh pr view`). A dependency is considered satisfied
when it is:
- **closed** on GitHub, or
- **not found** (deleted, transferred) — treated as done, or
- labelled **`agq/done-in-branch`** — closed by a PR merged into a feature branch.

If all deps are satisfied, the issue is promoted to `agq/to-be-taken` so the
next `pull` will import it.

```bash
agq promote
```

---

### `agq status`

Prints a table of all tasks showing ID, name, label, status, tries remaining, dependencies, and tags. Also lists any active locks.

```
ID    NAME                          LABEL       STATUS    TRIES DEPS                TAGS
------------------------------------------------------------------------------------------------
1     feat-auth                     root        done      0                         root
2     feat-api                      root        pending   3     feat-auth           root
3     feat-tests                    root        pending   2     feat-auth,feat-api  root,slow
```

---

### `agq process [--parallel] [--loop]`

The main scheduling loop:

1. Calls `recover` to release any stale locks.
2. Atomically claims the next **ready** task (pending, `tries_remaining > 0`, all deps done, no conflicting lock, exclusive SQLite transaction).
3. Executes it (see `exec` below).
4. Loops. When no task is claimable but some are still pending/running, sleeps `pollSeconds` then retries.
5. Without `--loop`: exits when the queue is fully empty. With `--loop`: keeps polling forever.

`--parallel` forks each task in a new thread instead of running sequentially.

```bash
agq process
agq process --parallel
agq process --loop
agq process --parallel --loop
```

---

### `agq exec <NAME>`

Executes a single named task directly (also used internally by `process`):

1. `git fetch origin <base-branch>`
2. `git worktree add <name> origin/<base-branch>`
3. Runs `<hook> prepare <label> <name> <instruction-file>` if a hook script is configured and exists.
4. Runs `agents-exe --agent-file <config> run --session-file <session.json> -f <instruction>`, capturing stdout as the commit message and stderr for error reporting.
5. **On agent failure**: writes the full stderr to `<sessionsDir>/<name>.err` inside the worktree, posts the last 100 lines as a comment on the originating GitHub issue (for `gh`-sourced tasks), marks the task `failed`, and stops.
6. Runs `agents-exe session-print <session.json>` and writes the output to `<sessionsDir>/<name>.session.md` inside the worktree.
7. `git checkout -b <name> && git add -A && git commit --no-verify -m <commit-msg>`
8. Runs the **static-checks hook** (if configured): `<static-checks-script> <label> <name> <instruction-file>`. If the script modifies any files a second commit is created (`Run static-checks for <name>`); a noop leaves the branch at one commit. stdout+stderr are appended to the PR body.
9. `git push -u origin <name>`
10. `gh pr create --base <target> --head <name> --label agq/agent-pr` (PR body includes static-checks output when non-empty)
11. Runs `<hook> check <label> <name> <instruction-file>` if the hook exists, posting its output as a PR comment.
12. Marks the task `done` and releases locks.

Session and error files live **inside the worktree** so they are committed with the work.

```bash
agq exec gh-42
```

---

### `agq retry <NAME> [--tries N]`

Resets a `failed` (or stuck `running`) task back to `pending` and restores its
`tries_remaining` to `N` (default: `defaultTries` from config). The task will
be picked up by the next `process` cycle.

```bash
agq retry gh-42
agq retry gh-42 --tries 1
```

---

### `agq mark-done <NAME>`

Immediately marks a task as `done` and releases any lock it holds, regardless of its current state. Useful for tasks whose work was completed outside of `agq` (e.g. a manual commit) or to unstick a stuck `running` task without going through a retry cycle.

```bash
agq mark-done gh-42
```

---

### `agq merge-prs`

Merges all open PRs labelled `agq/agent-pr` whose base branch is **not** the
repo's default branch (i.e. intermediate feature-branch PRs). Uses
`gh pr merge --merge --auto`.

After triggering the merge, `agq` parses `Closes / Fixes / Resolves #N` lines
from the PR body and adds the `agq/done-in-branch` label to every referenced
issue. This signals to `agq promote` that those issues are satisfied even though
GitHub will not auto-close them (the PR targets a feature branch, not `main`).

PRs that already target the default branch are skipped — GitHub handles closure
for those automatically.

```bash
agq merge-prs
```

---

### `agq clean [--do-it] [--force]`

Removes git worktrees for tasks that have a completed session log
(`<sessionsDir>/<name>.session.md`).

Without `--do-it`, prints a preview of what would be removed.
`--force` passes `--force` to `git worktree remove` for worktrees with uncommitted changes.

```bash
agq clean           # preview
agq clean --do-it
agq clean --do-it --force
```

---

### `agq recover`

Finds locks held longer than `lockStaleSeconds` without a running task and
resets those tasks to `pending`. Useful after a crash or `kill`.

```bash
agq recover
```

---

## Hook lifecycle

A single hook script (configured via `hooks`) is called at three points during task execution, distinguished by the first positional argument:

| Invocation | When | Arguments |
|------------|------|-----------|
| `prepare` | Before the agent runs | `prepare <label> <name> <instruction-file>` |
| `static-check` | After agent commit, before push | `static-check <label> <name> <instruction-file>` |
| `check` | After PR is created | `check <label> <name> <instruction-file>` |

The script runs with its working directory set to the project directory inside the worktree.

Each invocation is subject to `hookTimeoutSeconds`. If a hook phase exceeds the deadline it is cancelled (via `Control.Concurrent.Async.race`) and execution continues as if the hook had been skipped — the task is never failed solely because of a hook timeout.

### `static-check` — commit behaviour

| Outcome | Result |
|---------|--------|
| Script exits; no file changes | Branch has **one commit** (the agent's work) |
| Script exits; files changed | Branch has **two commits**: agent work + `Run static-checks for <name>` |

The combined stdout+stderr is appended to the PR body under a `## Static checks` heading (fenced code block). Empty output is omitted.

### Example hook script skeleton

```bash
#!/usr/bin/env bash
set -euo pipefail
phase="$1"; label="$2"; name="$3"; instr="$4"

case "$phase" in
  prepare)
    # e.g. install dependencies
    ;;
  static-check)
    # e.g. run linter/formatter — any file changes will be committed automatically
    ./scripts/lint.sh
    ;;
  check)
    # e.g. post extra diagnostics as a PR comment (stdout is used as body)
    ;;
esac
```

---

## Feature-branch DAG

When a chain of issues (A → B → C) all target the same feature branch (not
`main`), GitHub will not auto-close issue A when the PR for A merges into that
branch. The standard `agq` loop handles this transparently:

1. `agq merge-prs` auto-merges the PR for A into the feature branch and parses
   its `Closes #A` line → adds `agq/done-in-branch` to issue A.
2. `agq promote` sees issue A is labelled `agq/done-in-branch` → promotes issue
   B from `agq/wait` to `agq/to-be-taken`.
3. `agq pull` imports issue B and the agent works on it.

The label is intentionally left on issue A; it has no effect once B and C have
progressed, and it provides a clear audit trail.

---

## projectz task source

`agq projectz-process` takes its work from a [projectz](https://github.com/lucasdicioccio/projectz) project instead of the SQLite queue. agq keeps no state of its own: projectz says what is planned, what is blocked and who holds what, and a restarted agq starts from the plan again. The design record is the projectz spec "agq on projectz" (`specs/20261129-8ec79c35-agq-on-projectz.md` in the projectz repository).

### Configuration

Add a `projectz` block to `agq.json`:

```json
"projectz": {
  "baseUrl":    "https://projectz.example/api",
  "project":    "<project uuid>",
  "keyFile":    "/home/me/.config/agq/projectz-root.key",
  "repoTag":    "repo:agents-exe",
  "labels":     ["root", "architect"],
  "runtimeDir": "/home/me/.local/state/agq/keys",
  "cli":        "projectz"
}
```

| Field | Meaning |
|-------|---------|
| `baseUrl`, `project` | The projectz server's API base URL and the project id |
| `keyFile` | agq's **root** robot key (scopes `read`, `claim`, `mutate`), one line in a 0600 file outside every repository. Mint it from the app (Account ▸ Robots), not from another robot, so agq's failed takes are counted for agq alone |
| `repoTag` | Optional. Only features carrying this tag are taken |
| `labels` | Optional. The labels served, in preference order; default: the keys of `projects` |
| `runtimeDir` | Optional. Where the per-take child keys live (0700); default `$XDG_STATE_HOME/agq/keys`. Never inside a worktree |
| `cli` | Optional. The `projectz` CLI (on `PATH`, or an absolute path); it needs `release --failed` |

`projects`, `agents` and `hooks` stay keyed by label, as for the SQLite queue. `curl` must be on `PATH` (agq reads the features' tags with it; the key goes in curl's config on stdin, not on its command line).

### What agq takes

A feature is taken when it is a card of the **pinned plan**, in plan order, and:

- it carries the tag `agq:<label>` for a label agq serves (the first one in `labels` order picks the agent config and hooks) and, with `repoTag`, that tag too;
- it is not virtual, not archived or missing from the plan, not done, not in review, not blocked, not taken, and not `withheldFromYou` (too many failed takes by agq, until a person writes a note on it).

A tagged feature the plan did not place is never taken: if nothing is ever picked, the plan needs a re-solve, which agq never does. `agq projectz-next` prints what would be taken next and why the open cards are skipped.

Two features that must not run at once share a projectz resource with cap 1 (agq's tag locks): the solver keeps them in different steps and `take` refuses the second. agq holds no lock itself.

A feature's metadata key `agq/base-branch` sets its base branch; otherwise the repository's default branch.

### One take

1. Mint a child key from the root key (`read`, `claim`, `mutate`, one day), written to `runtimeDir`.
2. `projectz take`, then a `doing` note naming the label, the agent config and the worktree (`host:path`).
3. Write the prompt to `<taskDir>/<feature id>.md`: the feature's name and the PR marker, its filing note (the oldest), the newest note tagged `spec` when it is not the filing note, the briefing (`projectz brief`) when its blockers were answered, and after a failed take the newest `take-failed` note and every note a person wrote since.
4. Run the usual pipeline (worktree `pz-<8 hex>`, `prepare` hook, agents-exe, commit, `static-check` hook, push, PR, `check` hook). The hooks and agents-exe run under `projectz run --feature <id>`, which reports their seconds to the child key, and with every `PROJECTZ_*` variable removed: the agent never gets a key.
5. On a PR: the PR body carries ``projectz feature `<id>` ``, the line projectz's merge webhook matches, and agq runs `projectz finish <id> --pr <url> --branch <branch> --commit <sha>`. The PR stays open for a person or the relay; agq never merges.
6. On a failure (agents-exe failed, no changes, worktree, push or `gh pr create` failed): `projectz release <id> --failed` with the reason and the last 100 lines of stderr. The worktree stays for a person to read.
7. Revoke the child key and delete its file, whatever happened.

`projectz-process` works one feature at a time and tries each feature at most once per round; it exits when nothing is eligible, or with `--loop` sleeps `pollSeconds` and reads the plan again. A `429` on `take` (the robot's take budget is spent) stops it with exit code 75. If `projectz run` refuses the seconds budget (exit 69 or 75), agq posts a note, releases the feature without counting a failure, and stops on 69.

```bash
agq projectz-next
agq projectz-process
agq projectz-process --loop
```

Not done yet: `--parallel`, per-feature resources created from tags (a projectz-side card), and branch chains where a blocker that landed in a feature branch releases its dependents.

---

## Task Sources

Tasks carry a **source** that records where they originated:

| Source | Stored as | Created by |
|--------|-----------|------------|
| `SourceLocal` | `local` | `agq add` |
| `SourceGithub N` | `github:42` | `agq pull` (carries the issue number) |
| `SourceProjectz id` | never stored | `agq projectz-process` (carries the feature id; see [projectz task source](#projectz-task-source)) |

The source is used to decide whether to post failure comments back to GitHub.
New trackers (Jira, Linear, …) will add new constructors without changing existing behaviour.

---

## Tries / Retry Logic

Each task has a `tries_remaining` counter:

- Set to `defaultTries` (or `--tries N`) when the task is created or imported.
- Decremented by 1 each time the task is claimed for execution.
- A task with `tries_remaining = 0` is **not** scheduled even if it is `pending`.
- `agq retry` restores `tries_remaining` so the task can run again.

This prevents a permanently broken task from spinning in an infinite retry loop.

---

## Database Schema

```sql
tasks        -- one row per task; status: pending | running | done | failed
task_deps    -- (task_id, dep_name)  — dep resolved by name at claim time
task_tags    -- (task_id, tag)       — lock scope
locks        -- (tag, task_name, acquired_at) — held while a task runs
```

A task is **ready** when:
- `status = 'pending'` and `tries_remaining > 0`
- Every row in `task_deps` has a corresponding `tasks` row with `status = 'done'`
- None of its tags appear in `locks`

The claim query runs inside an SQLite exclusive transaction, making it safe to
run multiple `agq process` instances concurrently.

---

