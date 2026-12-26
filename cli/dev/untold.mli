(** What good builds have led to, as long as nobody has been told. A verdict waits for the tests and for a server that it has started;
    when the next build is done before that, or fails, it is told with the one after it, and nothing gets lost.

    {[
      let untold = ref None in
      let build : Untold.t = { trigger = [ "server.ml changed" ]; served = Backend_restart; build_ms = Some 210.; warnings = []; tests = None } in
      untold := Some (Untold.after !untold build)
    ]} *)

(** [trigger]: dune's trigger phrases (["<path> changed"]). [warnings]: what the compilers said of files that they accepted. [tests] are [None]
    when none have run. *)
type t = { trigger : string list; served : Verdict.served_change; build_ms : float option; warnings : Diagnostics.problem list; tests : Dev_tests.summary option }

(** A build and what was untold before it, as one: all that has changed, the most that became of the running app, the warnings of
    files that were not changed again, and of each library the tests that ran last. *)
val after : t option -> t -> t

(** To tell of it. *)
val verdict : t -> affected:Affected.t -> Verdict.build_ok
