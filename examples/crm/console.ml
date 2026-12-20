(* `fennec console` — the whole book in a REPL, on the dev database. Booted with the server's own accounts
   setup (Access.accounts), so a phrase is authorized exactly as a request is:
     Sheet.undo_import ("<mara's id>", "<batch>");;
     Pulse.Schedule.run_due ();;   (the morning nudge, now) *)
let () = Fennec.console_run ~accounts:Access.accounts ()
