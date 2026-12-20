(* booted with the server's own accounts setup, so a phrase is authorized exactly as a request is *)
let () = Fennec.console_run ~accounts:Access.accounts ()
