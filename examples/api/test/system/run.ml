(* The System-suite entry point — runs every registered [let%system] scenario and exits with the
   right code. The scenarios live in the sibling [*_test.ml]; you never edit this. *)
let () = exit (Fennec_hunt.System.run ())
