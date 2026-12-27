(** What came of a save, or of the server without one: the one value that the terminal and the agent journal both tell, so they never disagree. *)

(** A server that ended by itself: how ({!Server_line.ending}), and what it said. *)
type crash = { ending : string; said : string list }

(** What became of the running app after a good build. *)
type served_change =
  | Backend_restart  (** a new server serves, and the pages are loaded again *)
  | Backend_slow  (** it has not said yet that it serves *)
  | Backend_crash of crash  (** it ended before it did *)
  | Patched  (** the open pages run the new code without being loaded again, and a new server serves *)
  | Full_reload
  | Css_only
  | No_served_change

(** What came of the tests that the save concerns. [said] is hunt's report. *)
type tests = No_tests | Tests of { passed : int; failed : int; ms : float; said : string }

(** The dev server is up: its address, and the app that is watched. *)
type ready = { url : string; dir : string }

(** A build that went well, and what followed from it. *)
type build_ok = {
  trigger : string list;  (** the files that were saved, by their paths in the project *)
  served : served_change;
  build_ms : float option;  (** from the save until all of this was so *)
  warnings : Diagnostics.problem list;  (** of files that were compiled for it: they are said once *)
  tests : tests;
  affected : Affected.t;
}

(** A build that did not. *)
type build_failed = {
  trigger : string list;
  diagnostics : Diagnostics.problem list;
  raw : string;  (** the compiler's own words, for when nothing parsed *)
  last_good_serving : bool;  (** the server from before still serves *)
  affected : Affected.t;
}

type t =
  | Ready of ready
  | Build_ok of build_ok
  | Build_failed of build_failed
  | Server_crash of crash  (** a server ended, and not because of a save just made *)
  | Server_restart  (** a server that had ended serves again *)
  | Stopped

val findings : t -> Fennec_fastlane.Finding.t list
(** Its problems, without line numbers in their names, so that one is still the same after it has moved: each diagnostic of a failed build (one of its raw output when none
    parsed), a server that a save keeps from starting, each failing test. *)

val agent_event : t -> string * string * string list * float option * (string * string) list
(** For the journal: the kind, the summary that a hook hands to an agent, the files, the milliseconds, and the same once more for machines. *)
