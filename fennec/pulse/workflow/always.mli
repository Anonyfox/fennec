(** What always runs, on one of the servers: [let[@always] follow_the_mailbox () = …]. If that server goes, another one has it. *)

val register : name:string -> (unit -> unit) -> unit
val start : sw:Eio.Switch.t -> clock:_ Eio.Time.clock -> unit

val names : unit -> string list
val reset : unit -> unit
