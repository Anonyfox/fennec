# Agent Fastlane Dev Loop

Fennec's human `fennec dev` loop is already the source of truth for application
build state, last-good serving, reload kind, affected surface, diagnostics, and
unit test results. The agent fastlane adds one bridge: a post-tool hook can
block on that dev-loop verdict and inject it into the next model step.

Scope: this is for applications being developed with Fennec. It is not the
framework-internal loop for editing this repository; Fennec framework and
monorepo work uses direct focused `dune build` / `dune runtest` checks.

The normal path is intentionally small:

```sh
fennec dev --agent --attach --port 9123
```

`--attach` asks Fennec to install one guarded user-level hook for the active
coding harness. The hook is cwd/root guarded, so it does not run for unrelated
repositories. Internally the installed hook runs:

```sh
fennec agent hook --timeout 12
```

After that, the agent edits the application normally. The first edit that reaches the hook
injects a post-edit model block starting with
`Fennec dev feedback after this tool`. Agents should consume that block as the
dev verdict and should not tail logs, run `dune build`, run `dune runtest`, or
use explicit wait commands after every application edit.

## Hook Contract

`fennec dev --agent` keeps the normal terminal UI and additionally writes an
append-only JSONL event journal under the agent state directory. Each event has
a monotonic id. The hook command reads that journal and emits
`hookSpecificOutput.additionalContext` JSON for harnesses that support command
hooks.

The post-tool hook is stateful. Without any explicit marker from the harness it
uses a persisted cursor, skips the initial `ready` event, and returns the next
undelivered Fennec verdict. This matters because fast builds can settle before
the hook process starts; the hook must still catch that already-written event.
On success the cursor advances, so later hook calls do not replay stale
feedback.

Harnesses that pass explicit event ids can still do so; those are low-level
implementation details. They are not the public agent workflow.

Every hook wait is deadline-bounded. On timeout or dead devserver, the hook
still returns model-visible context instead of hanging the agent.

### Exact settle (no grace guess)

The verdict for an edit is the watcher's, never a timing guess. A relevant edit
makes dune's watcher start a cycle within ~13 ms; the hook returns that cycle's
settle. When nothing starts within a short react window (60 ms), the hook drops
a **sync cookie** — a uniquely named `.fennec-sync-<pid>` file in the workspace
root, a directory dune watches, so it always starts a cycle — and because the
file-event stream is ordered, dune has then seen the edit too. That cycle
settles either with real work (the verdict) or as **churn**, and the edit is
inert: the hook stays silent. The cookie is removed the moment the watcher
reacts; only journal lines written after the cookie count as its reaction.

`churn` is a journal event kind the supervisor assigns to a cycle no edit stands
behind: every trigger is a directory-listing change, nothing was served
differently, no tests ran (the cookie, an editor swap file, a new file nothing
builds from). The hook never hands a churn cycle to an edit as its verdict.

Measured on the API example (2026-12-19), editing a doc nothing builds from:
the previously installed hook waited out its 12 s timeout; the exact sync
answers in 427–463 ms. A code edit's verdict arrives in ~210 ms.

Hook payloads are read structurally (parsed JSON, first matching key in the
tree): indifferent to the harness's formatting and never fooled by key-like
text inside a string value such as a Write's file content.

### Shell runs

Agents also write files from the shell (`sed -i`, heredocs, scripts, a branch
checkout), so the matchers cover each harness's shell tool (Claude `Bash`,
Codex `shell`/`exec_command`/`local_shell`, Gemini `run_shell_command`, Vibe
`bash`; Cline fires on every tool and is classified by name; Cursor reports
shell through its own `*ShellExecution` events, not covered). A shell run gets
the react window but never a sync cookie — most runs only read: if the watcher
starts a cycle the run gets that verdict, otherwise the hook is silent at once.
Measured live: read-only `ls` 77–83 ms silent; `sed -i` on a source file, the
exact verdict in 210 ms.

### The hook binary

The installed hooks name a binary that must outlive the dev server: a missing
command would break every edit in every repo. An installed `fennec` is used as
it is. A `_build/` artifact (running fennec from a checkout) is copied
atomically to `$XDG_STATE_HOME/fennec/bin/fennec` (else
`~/.local/state/fennec/bin/fennec`) and the hooks name the copy — the same
version as the dev server that attached, surviving `dune clean`.

Outside any fennec project a hook costs one process start: 6.4 ms measured
(pure start 6.3 ms), so a pre-runtime fast exit is not worth a C shim.

## Verdicts

Agent output is rendered from the same internal dev verdict each cycle. Green
build settles are emitted after the test lane has had its chance to run, so the
agent sees the complete consequence of the edit rather than an early partial
signal.

Verdicts include:

- served change: backend restart, reload, CSS hot-swap, or no served change
- affected surface: backend, component, route, app, styles, assets, tests,
  config when inferable
- unit test result when tests ran
- build timing fields
- focused compiler diagnostics with file/line/code frame on failures
- last-good serving state on failures

Test-only edits are first-class. A successful test-only settle reports
`build ok · no served change`, `affected: tests`, and the test tally.

## Several agents on one dev server

Each verdict carries its problems as **findings**: every diagnostic of a failed build, and every
failing test, with a line-free identity (`Finding`). The key is the file plus the message's first
line with its numbers blanked, so an error that moves because something above it changed is not
"new". The dev supervisor, the journal's one writer, attributes them (`Ownership`):

- each session's pre-edit `mark` appends `{session, file}` to `writes.jsonl`;
- a finding seen before keeps its owners;
- a new one goes to the sessions that wrote its file since the last verdict;
- failing that, to the sessions that wrote a file it **reads**: the module graph dune already
  recorded (its ocamldep `.d` files, read in a few ms by `Depgraph`). If A changes `link.mli` and
  `index.mlx` breaks, A owns the error, not B, who was editing the unrelated `cart.ml`;
- failing that (the graph can't place it), it goes to every session that wrote anything;
- failing that, it goes to no one: an unclaimed edit (a human's), which every session sees.

Each hook answers its own session as a **delta** (`Session`). Its new findings come in full; ones it
already heard come as one `still failing, reported before` line; ones that went away come as
`fixed since your last verdict: N`. Other sessions' findings come as one `not yours` line naming the
files. A payload without a session id is the anonymous session, which owns everything (single-agent
behaviour).

**The stop gate.** `fennec agent stop`, installed as the turn-end hook, keeps a session going once
per verdict while that verdict holds problems its own edits introduced. It never does so for an
unclaimed or another session's problem, a repeated stop on the same verdict goes through, and a turn
the user aborted (or that errored) is never continued. Each harness speaks its own contract:

| harness | hook | "keep going" output |
|---|---|---|
| Claude Code | `Stop` (no matcher) | `{"decision":"block","reason":…}` |
| Codex | `Stop` (matcher ignored by Codex; carried so the trust hash has the pre/post shape) | `{"decision":"block","reason":…}` — the reason becomes the next prompt |
| Cursor | `stop` (matched against `Stop`) | `{"followup_message":…}` — submitted as the next user message; Cursor's `loop_limit` (5) caps it too |

Gemini and Vibe get no stop gate.

## Recovery

Agents may run this cheap recovery command:

```sh
fennec agent status
```

`status` reports pid/root/events, the latest id and summary, the configured port
when known, and whether the recorded dev pid is alive. It is for inspection and
recovery, not the normal feedback loop.

## Dynamic Attach

`--attach` is the product surface for dynamic attach from a running chat. It
must not create repo-local instruction or hook files. It installs user-level
harness config with a Fennec marker and a root guard, and should dedupe previous
Fennec hooks for the same root.

Dynamic attach has two observable states:

- installed: Fennec wrote the harness hook config
- live: a subsequent edit injected `Fennec dev feedback after this tool`

Only the live state saves model calls. Installation output is setup status; the
post-edit feedback block is the useful fastlane signal.

## Claude Code

Claude Code command hooks can point `PostToolUse` or `PostToolBatch` at:

```sh
fennec agent hook --timeout 12
```

Use batch hooks when available, because they coalesce multifile edits into one
feedback verdict before the next model call. Use per-tool post hooks when batch
hooks are unavailable.

Do not teach Claude to run explicit waits after edits.

Observed local result on 2026-06-09: Claude Code 2.1.81 in a fresh
`claude -p --model haiku` session did pick up the `~/.claude/settings.json`
change made by `fennec dev --agent --attach` while the session was already
running. The next Edit tool fired the PostToolUse hook and injected:

```text
Fennec dev feedback after this tool:
examples/site/web/components/stats.mlx changed backend restart
affected: backend; component stats
tests 15 passed, 0 failed · 1 lib
```

## Codex

Codex command hooks support the same Fennec bridge. Fennec writes
`~/.codex/hooks.json` and the matching trusted hash in `~/.codex/config.toml`,
guarded to the project root.

When command hooks are available for file-editing tools, wire the post-tool hook
to:

```sh
fennec agent hook --timeout 12
```

Interactive hook-capable sessions then get true evented feedback for native
application edits. Agents should treat that injected feedback as the normal
compile/test signal, not add ad-hoc build/test probes after every application edit.

Compatibility note from local verification on 2026-06-09:

- Codex CLI 0.138.0 fresh interactive sessions fired the trusted PostToolUse
  hook after `apply_patch` and injected model-visible Fennec feedback.
- Codex CLI 0.138.0 did not hot-load a hook installed by
  `fennec dev --agent --attach` in the same already-running chat before the
  next `apply_patch`. The edit changed the file and the Fennec journal recorded
  the verdict, but no Codex `PostToolUse hook` event appeared in the transcript.
- `codex exec` is not a reliable proof path for this feature; use an
  interactive session transcript that shows `PostToolUse hook` and the Fennec
  feedback block.

Verified in a running Codex desktop chat with a nested app on 2026-12-08:
a native `apply_patch` from the repository root edited an inline test in
`v2/`. The patch headers in `tool_input.command` identify the nested Dune
project for both hooks. The next model step received the verdict automatically
on a passing edit, an intentional failure and its repair. Shell writes do not
match this adapter's editor hook. The watcher discovers Dune's enabled inline
test libraries at startup, including runners that have never been built in the
fastdev profile.

## Native Future

The native bridge is a JSONL journal plus a blocking hook reader with a
persisted cursor and the exact sync above. Following the journal is event-driven
(`tail -f`), so a socket would save only the follower's spawn — measured, the
latency is the watcher's reaction and the build, not the transport. A socket
stays the path for server-side answers (per-session ownership, a stop gate),
and the product contract stays the same:

- start `fennec dev --agent --attach`
- prove the post-tool hook is live
- edit normally
- consume stable dev verdicts, not terminal output

## Mechanical Verification

Run focused direct Dune tests after changing the event journal or generated guide:

```sh
dune runtest cli/dev
```

Useful live checks:

- start `fennec dev --agent --attach` on an isolated port
- make one normal app edit and verify live attach injects `Fennec dev feedback after this tool`
- separately verify the hook catches feedback that settled before the hook process started
- make a unit-test-only edit and verify the verdict reports `affected: tests`
- restore the files and confirm the devserver stops cleanly

### Budgets (measured 2026-12-19, examples/api, M-series Mac, the installed hook binary)

| path | median | max | guarded by |
|---|---|---|---|
| code edit → exact verdict | 68 ms | 317 ms | sync-cookie tests (journal.ml) |
| inert edit (doc nothing builds) → silence | 435 ms | 441 ms | "inert edit … silent, fast" (< 0.5 s) |
| read-only shell run → silence | 81 ms | 85 ms | "shell silent, no cookie" (< 0.5 s) |
| hook outside any fennec project | 6.4 ms | — | process start |

Every live answer is appended to `answers.jsonl` in the agent state dir (harness, tool, edit/shell,
verdict/silent/timeout, latency; rotated at 512 KB). `fennec agent status` ends with the summary of
the most recent 500: `answer.<kind>.<outcome>=n=… p50=…ms p90=…ms` — "the hooks feel slow" is
something to read, not guess.

