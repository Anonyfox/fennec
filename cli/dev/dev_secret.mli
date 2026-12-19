(** The dev server's stable app secret: [fennec dev] exports [FENNEC_SECRET] from
    [<root>/.fennec/secret] (created once, 0600) unless it is already set, so a backend restart keeps
    you logged in. Production must set the variable itself (a server that signs sessions or accounts
    cookies refuses to boot without it — see [Paw.Secret]). *)

(** [<root>/.fennec/secret]. *)
val path : root:string -> string

(** Export the stable secret into this process's environment (inherited by the dev server), unless
    [FENNEC_SECRET] (or the legacy [FENNEC_ACCOUNTS_SECRET]) is already set. *)
val ensure : root:string -> unit -> unit
