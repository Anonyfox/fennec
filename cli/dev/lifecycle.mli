(** Occasional-use lifecycle helpers behind [fennec clean].

    [clean ~root ~db ~force ()] removes all that was built, [_build], and is its exit code: it refuses while a [fennec dev]
    runs here, and dune does while another build is under way. With [~db:true] it ALSO resets the dev database:
    - embedded default (no [MONGO_URL]) → deletes [.fennec/db] (every per-port dev DB);
    - explicit [burrow://] → deletes the files of this one database, and its folder if nothing else is in it;
    - external mongo ([mongodb://]) → drops the DEV database via the driver — never the per-suite
      [fennec_test_*] databases.

    Build artifacts and the dev DB are separate concerns; the dev DB lives OUTSIDE [_build] precisely so
    a plain [clean] (or [dune clean]) never touches it. The dev DB and any test/e2e DB are always in
    disjoint locations, so a [--db] reset can never trip over a test run.

    Destructive DB resets are gated: [~force] bypasses the prompt, a TTY asks for confirmation, and a
    non-TTY (CI) without [~force] refuses (so a CI step never silently wipes data). A database that is still
    there for one of these reasons, or since it could not be dropped, is no success: the exit code is 1. *)
val clean : root:string -> db:bool -> force:bool -> unit -> int
