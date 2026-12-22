(** Discover and run inline test runners in the dev loop.

    After a green settle from [dune build --watch], the supervisor calls {!run_changed}
    to re-execute only the runners whose inputs changed. Test results are captured
    (not streamed to stdout) so the supervisor can render them in its own UI. Tests run
    AFTER the server restart/livereload — they never gate the page. *)

(** A discovered inline test runner. *)
type runner = {
  lib : string;     (** the library name (e.g. "fennec_core") *)
  exe : string;     (** absolute path to the built runner exe *)
  target : string;  (** workspace-relative dune build target for the exe *)
}

(** The live state: tracked runners + their last-seen mtimes. *)
type t

(** Discover inline test runners under [root] (the workspace root). Uses [dune describe tests] before the watch starts,
    falling back to existing runner artifacts on older Dune versions. Returns build targets to add to [dune build --watch]. *)
val create : ?watch_roots:string list -> root:string -> unit -> t

(** What the watch must build for the tests. With a warm worker attached, a runner whose chain derives
    contributes exactly the bytecode objects the worker loads (its local libraries' [.cma]s + the runner
    [.cmo]) — never its native exe, whose relink is the single largest per-edit cost and which the warm
    path never runs. Any other runner (or all of them, with no worker) contributes its native exe.
    Depends on the worker and the primed describe: call after both, and re-plan the watch when either
    changes. *)
val targets : t -> string list

(** Seed each runner's last-seen input time (the newest of its warm objects, else its native exe) before
    the watch loop starts. A missing input reads [0.0], so its first build still counts as a change. *)
val prime : t -> unit

(** How many builds this module requested THROUGH the running watcher ([dune rpc build] of a native
    runner, after a warm-path failure) since the last call. The watcher reports each as a settle with no
    edit behind it; the supervisor drops that many. Resets the count. *)
val take_rpc_settles : t -> int

(** Attach (or detach with [None]) the resident warm test worker. While set, {!run_changed} tries the
    worker first per runner and falls back to the cold native exe on any miss. *)
val set_worker : t -> Test_worker.t option -> unit

(** Reset the per-target chains (they re-derive from the cached [dune describe]). The describe itself
    is re-read where staleness shows: a chain that fails to load re-reads it (lock-free, in its own
    build dir) and, when the library graph moved, retries warm on the new chain. *)
val invalidate_chains : t -> unit

(** Start reading what dune knows of the workspace (libraries, test runners) at dev-server boot, so the
    first edit's tests start warm. It runs in the background until the function returned is called, which
    waits for it. Best-effort: a failure just leaves cold-fallback. *)
val start_describe : t -> unit -> unit

(** Re-read the library graph now (a build named a target that no longer exists); when it moved, the
    chains and runners re-derive and {!take_replan} answers true. *)
val refresh : t -> unit

(** Whether a describe re-read since the last call changed what the warm path loads — the watch must
    then be re-planned ({!targets}) so later edits rebuild the new objects. Resets the flag. *)
val take_replan : t -> bool

(** How a {!result} was produced: [Cold] = the native exe one-shot; [Warm] = the resident worker. *)
type via = Warm | Cold of string (** why it could not run warm: no worker, no chain (and why), a load failure *)

(** Per-library test result: pass/fail counts, captured output, wall time, and — for the warm path —
    the worker's Dynlink/run split ([dynlink_ms]/[run_ms] are 0 on the cold path). *)
type result = {
  lib : string;
  passed : int;
  failed : int;
  output : string;
  ms : float;
  via : via;
  dynlink_ms : float;
  run_ms : float;
}

(** Aggregated result across all re-run libraries: per-lib {!result} list plus total tallies. *)
type summary = { results : result list; total_passed : int; total_failed : int; ms : float }

(** Re-run every runner whose inputs advanced since the last call (warm via the worker when attached +
    derivable, else cold — a warm runner whose worker run fails gets its native exe built on demand
    through the watcher). Returns [None] if nothing changed. Captures output so the dev UI can display
    it without interleaving stdout. *)
val run_changed : t -> summary option

(**/**)

(* test-only: inject a [dune describe workspace] string directly (exercises the warm chain→worker
   path without spawning dune, which would deadlock under [dune runtest]). *)
val set_describe_for_test : t -> string -> unit

(* test-only: set the discovered runners directly, bypassing the filesystem scan. *)
val set_runners_for_test : t -> runner list -> unit
