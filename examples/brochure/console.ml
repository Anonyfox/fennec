(* `fennec console` — a REPL with the whole app + framework loaded, no HTTP server. It boots the same
   runtime as the server (Fennec.console_run, never Fennec.serve), so `fennec dev` discovery ignores it. *)
let () = Fennec.console_run ()
