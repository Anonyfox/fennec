(* `fennec console` — the whole app in a REPL, on the dev database. Booted with the server's own accounts
   setup (Access.accounts), so a phrase is authorized exactly as a request is. *)
let () = Fennec.console_run ~accounts:Access.accounts ()
