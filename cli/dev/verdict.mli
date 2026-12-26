(** The ONE dev-loop outcome as a sum type: what the server did (restart / reload / css / nothing),
    whether tests ran and how, or a build failure with parsed diagnostics. {!agent_event} encodes it
    for the agent journal, and the human UI renders the same value — so the two can never disagree
    about what just happened. *)

(** A server that ended by itself: how ({!Server_proc.ending}), and what it said ({!Server_proc.said}). *)
type crash = { ending : string; said : string list }

(** What became of the running app after a good build. *)
type served_change =
  | Backend_restart  (** the server was started again and serves *)
  | Backend_slow  (** it was started again and has not said yet that it serves *)
  | Backend_crash of crash  (** it ended before it did *)
  | Full_reload
  | Css_only
  | No_served_change

type warm_timing = { dynlink_ms : float; run_ms : float }
(** The warm worker's cost, summed across libs: Dynlink of the chain + the test run. *)

(** HOW the re-run tests ran — always stated. [Warm] when every lib took the resident worker; else
    [Cold] with one ["lib: reason"] per cold lib (a cold run is 10–100× slower, so the cause must show). *)
type test_via = Warm of warm_timing | Cold of string list

(** What came of the tests that the edit concerns. *)
type test_verdict =
  | Tests_not_wired
  | Tests_not_changed
  | Tests_passed of { passed : int; libs : int; ms : float; via : test_via }
  | Tests_failed of { passed : int; failed : int; libs : int; ms : float; failures : (string * string) list; via : test_via }
      (** [failures] = [(lib, runner output)]; the verdict text keeps only the failing lines *)

(** The dev server is up: its address, and the target that is watched. *)
type ready = { url : string; dir : string }

(** A build that went well, and what followed from it. *)
type build_ok = {
  trigger : string list;  (** dune's trigger phrases (["<path> changed"]) *)
  served : served_change;
  build_ms : float option;
  warnings : Diagnostics.problem list;  (** of files that were compiled for it: they are said once, for dune repeats none *)
  tests : test_verdict;
  affected : Affected.t;
}

(** A build that did not. *)
type build_failed = {
  trigger : string list;
  diagnostics : Diagnostics.problem list;
  raw : string;  (** the raw compiler output, for when nothing parsed *)
  last_good_serving : bool;  (** the previous build keeps serving *)
  affected : Affected.t;
}

(** One outcome, which the agent journal and the terminal both tell. *)
type t =
  | Ready of ready
  | Build_ok of build_ok
  | Build_failed of build_failed
  | Watcher_restart of string list  (** dune ended, with these last words, and is started again *)
  | Watcher_exit of string list  (** dune does not stay up, and nobody tries again *)
  | Server_crash of crash  (** a server ended, and not because of an edit just made *)
  | Server_restart  (** a server that had ended serves again *)
  | Stopped

(** The path that a trigger phrase names: ["web/x.ml"] of ["web/x.ml changed, and 2 more changes"]. *)
val trigger_path : string -> string

(** The verdict's problems as line-free findings (each diagnostic of a failed build — one from its raw
    output when none parsed —, a server that an edit keeps from starting, each failing test). [[]] for a
    clean verdict. *)
val findings : t -> Fennec_fastlane.Finding.t list

val agent_event : t -> string * string * string list * float option * (string * string) list
(** The journal encoding: [(kind, summary, trigger, build_ms, fields)]. The summary is the text an
    agent hook injects (served change, affected surface, tests line with warm/cold, first diagnostic);
    the fields are the machine-readable twin ([tests], [test_via], [test_cold], …). *)

val with_written : is_dir:(string -> bool) -> written:string list -> t -> t
(** A build verdict's triggers named by the files a session WROTE since the last verdict ([written],
    from its pre-edit marks): dune names only a burst's first change, often a directory (["." changed,
    and 6 more changes]); the label then says nothing. Dune's own file triggers the session did not
    write are kept, directories dropped. Unchanged when nothing was written. *)

val is_churn : is_dir:(string -> bool) -> t -> bool
(** A settle that answers NO edit: nothing served, no tests, and every trigger a DIRECTORY change
    (a file created or deleted somewhere — e.g. the fastlane's own sync cookie). The supervisor tags it
    ["churn"] so a hook never reports it as an edit's verdict. *)

val tests_of_summary : Dev_tests.summary option -> test_verdict
(** The test verdict of a run ([None] = no lib re-ran): passed/failed tallies + {!test_via}. *)
