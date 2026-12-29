(** Machine-readable dev-loop events for agent hooks.

    This is deliberately separate from {!Ui}: humans keep the terminal UI, while
    agents wait on a small append-only JSONL journal. *)

type t
(** Handle for the append-only agent event journal of one [fennec dev] session.

    A value owns paths and sequencing for the current workspace root; callers use
    it to emit build/test/verdict events without knowing the on-disk layout. *)

val dir_of : root:string -> string
(** Where a project has it: [.fennec/agent]. *)

val start : ?dir:string -> ?port:int -> ?door:string -> root:string -> unit -> t
(** Create the state directory, truncate the event journal for this dev session,
    and write status metadata. [door] is where a hook asks ({!Door}). *)

val dir : t -> string
(** State directory used by this journal. Useful for printing attach hints and
    for handing the same directory to hook/wait helpers. *)

val events_path : dir:string -> string
(** Path to the JSONL event journal inside [dir]. Agents wait on this file; it is
    truncated on each fresh dev-session start. The ids go on, so whoever waits for what comes after one hears of a session that has begun since. *)

val errors_path : dir:string -> string
(** Path to the SEPARATE runtime-HTTP-error JSONL stream inside [dir]. Deliberately distinct from
    {!events_path}: a flood of async request failures must never disturb the edit→verdict id sequence
    that mark/wait depend on. Also truncated on each fresh dev-session start. *)

val status_path : dir:string -> string
(** Path to the small status JSON file inside [dir]. This gives humans and
    agents a cheap way to see whether a dev server is attached and where events
    are being written. *)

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
    verdict's problems. *)

val emit_error : t -> Paw.Access.t -> unit
(** Append one failed request ({!Paw.Access.is_error}) to the runtime-error stream ({!errors_path}).
    Independent id space, so the edit→verdict journal is untouched. *)

val latest_id : dir:string -> int option
(** Latest event id in the journal, if any. *)

val door : dir:string -> string option
(** Where the dev server of this directory is asked, or the last one was. *)

val port : dir:string -> int option
(** The first port of the dev server of this directory, while one runs. *)

val verdict_after : dir:string -> int -> string option
(** The last verdict, if it is newer than that number. *)

val errors_after : t -> int -> string * int
(** The failed requests after that number, for an agent to read ([""]: none), and the number of the last. *)

val append_line : string -> string -> unit

val wait_next : ?after:int -> dir:string -> timeout:float -> unit -> (int * string, string) result
(** Block until there is a verdict with [id > after]: that a build has begun is none. Without [after], snapshots the
    current latest id first. Returns the event id and a short summary. *)

val status : dir:string -> string
(** Render the current attach status for [dir]. Missing files produce a
    conservative detached/dead status instead of raising. *)

val errors_report : dir:string -> ?after:int -> unit -> string
(** A terse human listing of recorded runtime HTTP errors for [dir] (one row per failure: status,
    method, path, timing, message). Stateless — pass [~after] to page past ids already seen. Powers
    [fennec agent errors]. *)

val json_escape : string -> string
(** Escape one string for the tiny JSON writer used by agent events. *)
