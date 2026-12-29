(** Cross-run orphan reaping.

    What a force-killed `fennec dev` leaves ends by itself (the server, the workers, dune through
    {!Lifeline}), in its own time. Each run records its child pids in [_build/.fennec_dev.pids]; the next
    run ends and waits for whatever the previous one left, so that no two fight for the build lock or a port.

    Reaping is GRACEFUL-first: it SIGTERMs the previous supervisor so its own handler stops the server,
    dune --watch (releasing the build lock and leaving a CONSISTENT build dir) and the rest in order,
    then SIGKILLs only stragglers and waits for the lock to free. A clean handoff this way avoids the
    half-written build dir and held lock a blanket SIGKILL would leave. *)

(** Parse a pidfile body into pids (one per line; blanks and garbage ignored). Pure. *)
val parse : string -> int list

(** Is a process command name one of ours (supervisor, dune, server, esbuild worker)? The identity
    gate that makes reaping recycle-safe — matched precisely (exact name / "fennec" prefix / ".bc"
    suffix), not by loose substring. Pure; exposed for testing. *)
val comm_is_ours : string -> bool

(** Is a process command name a fennec-CLI process (the supervisor or an internal worker sharing the
    command name)? These are the SIGTERM-for-graceful-shutdown targets in {!reap_stale}. Pure; exposed
    for testing. *)
val comm_is_fennec : string -> bool

(** Render pids as a pidfile body (one per line). Pure. *)
val render : int list -> string

(** The pidfile path for the dune project rooted at [root]. *)
val path_for : root:string -> string

(** Write [pids] to [path], the supervisor's first (best-effort). It is said there which folder it is in: in a copy of the project the file counts for nothing. *)
val record : string -> int list -> unit

(** The process of the [fennec dev] that runs in the workspace [root], if one does. *)
val running : root:string -> int option

(** End what the pidfile of the workspace around [cwd] records, and remove the file. A no-op outside of one. Best-effort;
    never raises. *)
val reap_stale : cwd:string -> unit
