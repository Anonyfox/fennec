(** Supervisor-side client for the resident warm test worker (cli/dev/worker/fennec_test_worker.ml).

    Pure transport: the pass/fail tally is parsed by the caller ({!Dev_tests}); here a run only carries the child's exit code,
    captured output, and timings.

    {[
      match Test_worker.spawn ~root () with
      | None -> () (* there is none: the tests run cold *)
      | Some worker -> (
        match Test_worker.run worker ~chain ~unless:a_newer_build_is_done with
        | Ok { exit_code = 0; _ } -> print_endline "passed"
        | Ok failed -> print_endline failed.output
        | Error Unwanted -> ()
        | Error Ended -> print_endline "the worker has gone")
    ]} *)

(** A worker that was started. *)
type t

(** The forked child's exit code, its captured combined output (timing sentinel already stripped), and
    the worker-measured timings. [exit_code <> 0] is a real test failure delivered over a healthy
    transport — NOT a fallback case. *)
type result = {
  exit_code : int;
  output : string;
  total_ms : float;   (** fork → reap *)
  dynlink_ms : float; (** Dynlink of the framework .cma's in the child *)
  run_ms : float;     (** load of the test .cmo — i.e. the test run *)
}

(** Why there is no {!result}. *)
type failure =
  | Unwanted  (** nobody wanted it any more *)
  | Ended  (** the worker has gone: by itself, killed, or because it gave no sensible answer *)

(** The project-local framework lib names the worker links with [-linkall]. Mirrors
    [cli/dev/worker/dune]; {!Test_chain.derive} consults it to decide warm-vs-cold. *)
val preloaded : string list

(** Start the worker's program: the [$FENNEC_TEST_WORKER] override, then the one built in the workspace, then the one next to the
    running exe. Nobody waits for it here, the first {!run} does. [None] where there is no such program, and the tests run cold.
    {!Stublibs.ensure} must have run first (the worker dlopens the project C stubs via the inherited [CAML_LD_LIBRARY_PATH]). *)
val spawn : root:string -> unit -> t option

(** Load the [chain] ({!Test_chain.objects}: app [.cma]s then the test [.cmo]) in a fresh child of the worker, with these [settings]
    in its environment, and wait for its {!result}: a worker that has just been started is waited for, too. [unless] is asked about
    ten times a second whether nobody wants the result any more: then the child is ended, whatever it does. *)
val run : ?settings:(string * string) list -> ?unless:(unit -> bool) -> t -> chain:string list -> (result, failure) Stdlib.result

(** Whether it has ever given a {!result}. One that ends before that will do so again. *)
val has_answered : t -> bool

(** Whether its program is still the one that it was started from, and not linked anew since. *)
val is_current : t -> bool

(** End it, and the run that goes on in it. It is waited for, two seconds at most, then it is killed. *)
val shutdown : t -> unit

(** The worker's process id (for pidfile bookkeeping). *)
val pid : t -> int

(**/**)

(* exposed for inline tests *)

(** Test-only: a request for the given library chain as the worker's wire string. *)
val encode_run : settings:(string * string) list -> string list -> string

(** Test-only: decode a [RESULT] header into (child exit code, total µs, dynlink µs, run µs,
    output length); [None] when malformed. *)
val decode_result_header : string -> (int * float * float * float * int) option

(** Test-only: where the test worker may live, in lookup order: [$FENNEC_TEST_WORKER], the build
    directory under [root], then next to the running executable. *)
val candidate_paths : root:string -> string list
