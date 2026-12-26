(** Discover and run inline test runners in the dev loop.

    After a green settle from [dune build --watch], the supervisor calls {!run_changed}
    to re-execute only the runners whose inputs changed. Test results are captured
    (not streamed to stdout) so the supervisor can render them in its own UI. Tests run
    AFTER the server restart/livereload — they never gate the page, and a newer build ends them.

    {[
      let tests = Dev_tests.create ~root () in
      let watch = Dune_watch.start (app @ Dev_tests.targets tests) in
      (* after each good build: *)
      match Dev_tests.run_changed tests ~unless:(fun () -> Dune_watch.news watch <> []) with
      | Ran summary -> Printf.printf "%d passed, %d failed" summary.total_passed summary.total_failed
      | Nothing_changed | Unwanted | Not_loaded _ | Worker_ended -> ()
    ]} *)

(** A discovered inline test runner. *)
type runner = {
  lib : string;     (** the library name (e.g. "fennec_core") *)
  exe : string;     (** absolute path to the built runner exe *)
  target : string;  (** workspace-relative dune build target for the exe *)
}

(** The live state: tracked runners + their last-seen mtimes. *)
type t

(** Discover inline test runners under [root] (the workspace root). Uses [dune describe tests] before the watch starts,
    falling back to existing runner artifacts on older Dune versions. A suite that has not ended after [patience] seconds is stopped
    and told: 300, or thirty times what [HUNT_LIMIT_S] gives a single test. *)
val create : ?watch_roots:string list -> ?patience:float -> root:string -> unit -> t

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

(** Attach (or detach with [None]) the resident warm test worker. While set, every runner that has a chain runs in it, any other one
    as its native exe. What a worker before this one could not load is tried again. *)
val set_worker : t -> Test_worker.t option -> unit

(** Start reading what dune knows of the workspace (libraries, test runners) at dev-server boot, so the
    first edit's tests start warm. It runs in the background until the function returned is called, which
    waits for it. Best-effort: a failure just leaves cold-fallback. *)
val start_describe : t -> unit -> unit

(** Whether a dune file of the app was added, written or removed since the library graph was read. Walks through its folders. *)
val has_new_stanzas : t -> bool

(** Re-read the library graph now, for {!has_new_stanzas} or a build named a target that no longer exists. Whether it moved: then
    chains and runners re-derive, and {!targets} may be others. *)
val refresh : t -> bool

(** How a {!result} was produced: [Cold] = the native exe one-shot; [Warm] = the resident worker. *)
type via = Warm | Cold of string (** why it could not run warm: no worker, no chain (and why), a load failure *)

(** Per-library test result: pass/fail counts, captured output, wall time, and — for the warm path —
    the worker's Dynlink/run split ([dynlink_ms]/[run_ms] are 0 on the cold path). *)
type result = {
  lib : string;
  target : string;  (** its runner's: two apps of a workspace both have a library [app] *)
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

(** Two rounds as one: of a library that ran in both, the later result. *)
val join : summary -> summary -> summary

(** What became of a round. *)
type round =
  | Nothing_changed
  | Ran of summary
  | Unwanted  (** a newer build was done before the round was *)
  | Not_loaded of runner * string
      (** the worker could not load what this runner is made of, and why: {!not_loaded}, and what {!targets} says then has to be built *)
  | Worker_ended  (** it has to be started again, or given up *)

(** Run every runner whose inputs have changed since it last ran in a round that came to its end, one after the other. [unless] is
    asked about ten times a second whether nobody wants the round any more: what runs then is ended, whatever it does. *)
val run_changed : ?unless:(unit -> bool) -> t -> round

(** A chain that did not load: either the library graph has moved, or this worker cannot carry the runner, which runs cold from now
    on. {!targets} are others afterwards, or the round is worth a second try. *)
val not_loaded : t -> runner -> string -> unit

(** The library whose tests run now, and since when. *)
val running : t -> (string * float) option

(**/**)

(* test-only: inject a [dune describe workspace] string directly (exercises the warm chain→worker
   path without spawning dune, which would deadlock under [dune runtest]). *)
val set_describe_for_test : t -> string -> unit

(* test-only: set the discovered runners directly, bypassing the filesystem scan. *)
val set_runners_for_test : t -> runner list -> unit
