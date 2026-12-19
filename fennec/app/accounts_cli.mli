(** The operator's accounts commands built into every server binary ([<server> accounts create |
    grant | revoke …]); {!Fennec.serve} dispatches here when argv[1] is ["accounts"]. *)

(** The argv tail after ["accounts"] when this process was started as an accounts command. *)
val requested : unit -> string list option

(** Run the command against the booted runtime (the process-native accounts instance) and return
    the exit code: 0 done, 1 refused (with the reason on stderr), 2 usage. *)
val run : string list -> int
