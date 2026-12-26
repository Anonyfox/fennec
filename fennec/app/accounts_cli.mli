(** The operator's accounts commands built into every server binary ([<server> accounts create |
    grant | revoke …]), as {!Operator} hands them on. *)

(** Run the command against the booted runtime (the process-native accounts instance) and return
    the exit code: 0 done, 1 refused (with the reason on stderr), 2 usage. *)
val run : string list -> int
