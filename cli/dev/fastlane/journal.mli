(** Machine-readable dev-loop events for agent hooks.

    This is deliberately separate from {!Ui}: humans keep the terminal UI, while
    agents wait on a small append-only JSONL journal. *)

type t
(** Handle for the append-only agent event journal of one [fennec dev] session.

    A value owns paths and sequencing for the current workspace root; callers use
    it to emit build/test/verdict events without knowing the on-disk layout. *)

val default_dir : root:string -> string
(** Default state directory for [root], using [FENNEC_AGENT_DIR] when set, then
    [XDG_STATE_HOME], then [$HOME/.local/state]. *)

val resolve_dir : ?override:string -> input:string -> unit -> string
(** Resolve the journal dir for a post-edit hook / pre-edit mark from the harness PAYLOAD, so the ONE
    global project-agnostic hook talks to the RIGHT project among many — in parallel and over time.
    Priority: [override] (--dir) > the edited file's project (an absolute [file_path] -> its
    [dune-project] root) > the payload [cwd]'s project > the process cwd. Both the mark and the hook
    resolve identically, so a pre/post pair always shares one journal. Journals are isolated by
    {!default_dir}'s md5(root), so correct resolution is full isolation — no cross-project talk. *)

val start : ?dir:string -> ?port:int -> root:string -> unit -> t
(** Create the state directory, truncate the event journal for this dev session,
    and write status metadata. *)

val dir : t -> string
(** State directory used by this journal. Useful for printing attach hints and
    for handing the same directory to hook/wait helpers. *)

val events_path : dir:string -> string
(** Path to the JSONL event journal inside [dir]. Agents wait on this file; it is
    truncated on each fresh dev-session start so ids are session-local. *)

val errors_path : dir:string -> string
(** Path to the SEPARATE runtime-HTTP-error JSONL stream inside [dir]. Deliberately distinct from
    {!events_path}: a flood of async request failures must never disturb the edit→verdict id sequence
    that mark/wait/hook depend on. Also truncated on each fresh dev-session start. *)

val writes_path : dir:string -> string
(** The sessions' write log: each session's pre-edit mark appends [{session, file}]; {!Ownership}
    attributes a verdict's findings from it. Truncated (with all session state) at each dev start. *)

val status_path : dir:string -> string
(** Path to the small status JSON file inside [dir]. This gives humans and
    agents a cheap way to see whether a dev server is attached and where events
    are being written. *)

val marker_dir : dir:string -> string
(** Directory for per-harness markers. A marker records the latest event id seen
    by a tool invocation so hooks can block for strictly newer feedback. *)

val emit :
  t ->
  kind:string ->
  ?summary:string ->
  ?trigger:string list ->
  ?ms:float option ->
  ?fields:(string * string) list ->
  ?findings:Finding.t list ->
unit ->
unit
(** Append one event. [fields] values are already scalar strings. The dev supervisor encodes its
    [Verdict.t] into these scalar fields (the lib stays free of the verdict type). [findings] — the
    verdict's problems, attributed by {!Ownership} — is what per-session feedback ({!Session}) and the
    stop gate ({!stop_reason}) read. *)

val sync_prefix : string
(** An agent's hook that has heard of nothing makes a file of this name in the project's root. Whoever watches the project says then whether anything is under way: if not, a [building] and a
    [churn], which is no verdict of any edit. *)

val emit_error : t -> Paw.Access.t -> unit
(** Append one failed request ({!Paw.Access.is_error}) to the runtime-error stream ({!errors_path}).
    Independent id space, so the edit→verdict journal is untouched. *)

val latest_id : dir:string -> int option
(** Latest event id in the journal, if any. *)

val wait_next : ?after:int -> dir:string -> timeout:float -> unit -> (int * string, string) result
(** Block until there is a verdict with [id > after]: that a build has begun is none. Without [after], snapshots the
    current latest id first. Returns the event id and a short summary. *)

val mark : dir:string -> input:string -> int
(** Snapshot the current latest id and, when possible, store it under the
    harness tool/session key found in [input]. *)

val feedback_text : ?harness:string -> dir:string -> timeout:float -> input:string -> unit -> string
(** The harness-AGNOSTIC post-tool feedback for one edit, and the heart of the always-on hook.

    Returns [""] — inject NOTHING — unless a dev server is live for [dir] AND it produced a settle
    verdict for this edit. A non-fennec edit (no journal), a stopped or killed server (the functional
    "detach"), and an INERT edit (one the watcher rebuilds nothing for — detected by no build-start
    marker within a short grace) all stay silent; only a real verdict is reported. On a live verdict it
    advances the read cursor (each reported once) and appends any new runtime-HTTP-error rows. The lower
    bound is an explicit override in [input] / the pre-tool mark / the read cursor. A "building" marker
    extends the wait to the full [timeout] so a slow build still lands on this edit. A harness adapter
    wraps the text in its own injection JSON — see {!Harness.render_feedback}.

    With a live server, every answer is appended to [answers.jsonl] ([harness], tool, edit/shell,
    verdict/silent/timeout, latency); {!status} summarizes the most recent ones. *)

val stop_reason : dir:string -> input:string -> string option
(** The stop gate for a harness's turn-end hook: [Some reason] when a dev server is live and the latest
    verdict holds problems this payload's SESSION introduced, at most once per verdict (block once, then
    let it stop). [None] without a session id, without a live server, or with nothing of its own. *)

val status : dir:string -> string
(** Render the current attach status for [dir]. Missing files produce a
    conservative detached/dead status instead of raising. Ends with the answer log's summary:
    [answers=N] and one [answer.<kind>.<outcome>=n=… p50=…ms p90=…ms] line each. *)

val errors_report : dir:string -> ?after:int -> unit -> string
(** A terse human listing of recorded runtime HTTP errors for [dir] (one row per failure: status,
    method, path, timing, message). Stateless — pass [~after] to page past ids already seen. Powers
    [fennec agent errors]. *)

val json_escape : string -> string
(** Escape one string for the tiny JSON writer used by agent events. *)

val payload_string : string -> string -> string option
(** [payload_string input name] — a string field of a harness hook payload (its stdin JSON), looked up
    structurally: the first [name] key in the parsed tree with a string value, the current level before
    deeper ones. Indifferent to the harness's formatting, and never fooled by key-like text inside a
    string value (a Write's file content). [None] for a missing field or a payload that isn't JSON. *)
