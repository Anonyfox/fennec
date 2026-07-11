(* The Http-suite entry point — runs every registered [let%http] block and exits with the right code.
   The suites live in the sibling [*_test.ml]; you never edit this. *)
let () = exit (Fennec_hunt.Http.run ())
