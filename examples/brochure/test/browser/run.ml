(* The Browser-suite entry point — runs every registered [let%browser] test (a fresh isolated page
   each) via the full runner: base_url from the booted instance, flags (--headed/--grep/--screenshots/…)
   from argv. This whole file is the runner; the tests live in the sibling [*_test.ml]. Never edit this. *)
let () = Fennec_hunt.Run.main_cli ()
