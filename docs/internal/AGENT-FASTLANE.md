# Agent Fastlane Dev Loop

Fennec's human `fennec dev` loop is already the source of truth for application
build state, last-good serving, reload kind, affected surface, diagnostics, and
unit test results. The agent fastlane adds one bridge: a post-tool hook can
block on that dev-loop verdict and inject it into the next model step.

Scope: this is for applications being developed with Fennec. It is not the
framework-internal loop for editing this repository; Fennec framework and
monorepo work uses direct focused `dune build` / `dune runtest` checks.

Once on a machine:

```sh
fennec agent attach
```

It installs one user-level hook into every coding harness that is there (`fennec dev --agent` does the same and then
runs). From then on there is nothing to start and nothing to remember: every `fennec dev` serves the hooks of its project, and
where none runs, the first edit of an app starts one. In a folder that is no Fennec app the hook is silent.

After that, the agent edits the application normally. The first edit that reaches the hook
injects a post-edit model block starting with
`Fennec dev feedback after this tool`. Agents should consume that block as the
dev verdict and should not tail logs, run `dune build`, run `dune runtest`, or
use explicit wait commands after every application edit.

## Hook Contract

Beside its terminal UI `fennec dev` does two things more: it writes an append-only JSONL
journal of its verdicts into `.fennec/agent/` of the project (for `wait`, `status` and people), and it opens a
**door**, a Unix socket whose path is in the `status` file. The hooks ask there (`Door`), and what each
session has yet to hear is decided at one place in the server's memory (`Desk`).

| hook | command | what it asks |
|---|---|---|
| before a tool | `fennec agent mark --quiet` | nothing: "session S begins call C, which names these files" |
| after it | `fennec agent hook --harness ID` | "it has ended": what came of what it saved |
| at the end of the turn | `fennec agent stop --harness ID` | "has S left something broken?" |

**The answer is exact, and there is no guess after some time.** The kernel tells the server of a save before
the write returns, and a tool has written before it says that it has ended. So the server looks for saves
first and then at the question, and knows:

- the session has saved something that is being decided: the hook waits, for exactly that verdict;
- it is decided already: it gets the verdict at once;
- nothing is built from what it saved, or it saved nothing: silence at once.

Nobody waits for somebody else's save. During the first build nobody waits either, for it can take minutes and has the
edit in it. A hook that gives up (`--timeout`) is told with the next one, so nothing gets lost.

### Without a dev server

An edit of a file in an app starts one (`On_demand`): `fennec dev --until-idle`, detached, with what it says in
`.fennec/agent/output.txt`. The agent is told that, and with its first verdict where the app runs. A shell run starts none, and neither does a file outside of an app.

- There is **one per project**, by a lock of the kernel's that is gone with its process. Two hooks at the same moment start one.
- A second worktree is a project of its own, with its own server, database and **port** (`Home_port`): 4000, or if another project's `fennec dev` has that, the next free hundred, which it
  then keeps in `.fennec/port`.
- It **ends when nobody has needed it for an hour**: no save, no hook, no request.
- `fennec dev` typed in a terminal takes over from it.
- Another program at 4000 moves nobody: it is named with its process, and the agent is told too.
- What a person has ended, with Ctrl-C or `fennec dev --stop`, **stays ended** until somebody types `fennec dev` again. One that could not start is not tried again either, and the
  agent is told why, once.

The payload is parsed, and a field looked up by its name wherever the harness nests it (`Payload`), never in
text inside of a string such as the content that a Write writes.

### Shell runs

Agents also write files from the shell (`sed -i`, heredocs, scripts, a branch
checkout), so the matchers cover each harness's shell tool (Claude `Bash`,
Codex `shell`/`exec_command`/`local_shell`, Gemini `run_shell_command`, Vibe
`bash`; Cline fires on every tool and is classified by name; Cursor reports
shell through its own `*ShellExecution` events, not covered). A run is asked about like an edit: one that only reads
is answered with silence as soon as the hook asks, one that writes gets its verdict.

### The hook binary

The installed hooks name a binary that must outlive the dev server: a missing
command would break every edit in every repo. An installed `fennec` is used as
it is. A `_build/` artifact (running fennec from a checkout) is copied
atomically to `$XDG_STATE_HOME/fennec/bin/fennec` (else
`~/.local/state/fennec/bin/fennec`) and the hooks name the copy — the same
version as the dev server that attached, surviving `dune clean`.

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
"new".

**Whose save it was** (`Windows`). A call is open from the hook before it to the hook after it. A file that an open call has
named is its session's, whoever else is at work. What no call has named is of all the calls that are open and have named nothing, as
shells do. A save while none is open is a person's, or a program's that runs by itself.

**Whose problem it is** (`Desk`). A problem keeps the saves that caused it: those of its file; failing that, those of the files that it
reads (the picture that the loop has of the app: if A changes `link.mli` and `index.mlx` breaks, A owns the error, not B, who was editing `cart.ml`); failing that, all since the last verdict.
Their sessions are its owners. A problem without an owner is everybody's.

Each hook answers its own session as a **delta**. Its new findings come in full; ones it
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

## Attaching

`fennec agent attach` writes user-level harness config with a Fennec marker, never a file of the project, and replaces what an earlier one wrote.
`fennec agent detach` removes it. Attaching has two states:

- installed: the hook is in the harness's config;
- live: an edit was answered with `Fennec dev feedback after this tool`.

A harness that reads its hooks at its start is live with the next session.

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
change made by `fennec agent attach` while the session was already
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
  `fennec agent attach` in the same already-running chat before the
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
match this adapter's editor hook. 

## Mechanical Verification

Run focused direct Dune tests after changing the event journal or generated guide:

```sh
dune build @cli/dev/runtest test/scale @install
./_build/default/test/scale/agents.exe      # with the variables of test/scale/README.md
```

`agents.exe` starts `fennec dev` on an app and runs the hooks as two sessions do at the same time: every sentence of this document about who hears what is
checked there, and measured.

### Budgets (measured 2026-12-27 by `agents.exe`, an app of 120 modules, the whole hook with its start)

| path | median | budget |
|---|---|---|
| code edit → its verdict, with the tests | 56 ms | 120 ms |
| shell run that writes → its verdict | 59 ms | 120 ms |
| edit from which nothing is built → silence | 11 ms | 40 ms |
| shell run that only reads → silence | 11 ms | 40 ms |

Every live answer is appended to `answers.jsonl` in `.fennec/agent/` (harness, tool, edit/shell,
verdict/silent/timeout, latency; rotated at 512 KB). `fennec agent status` ends with the summary of
the most recent 500: `answer.<kind>.<outcome>=n=… p50=…ms p90=…ms` — "the hooks feel slow" is
something to read, not guess.

