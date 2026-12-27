(** The server of an app that is being worked on: always one, and a new one after each change. *)

type t

val create : Forks.t -> t

val start : t -> folder:string -> settings:(string * string) list -> string list -> unit
(** One that is made of these files, there, instead of what there is. When it is said again before it has begun, the last word counts. *)

val step : t -> unit
(** To be called when the parent's {!Forks.waiting} has something to read, after its {!Forks.step}. *)

val is_starting : t -> bool
(** The new one has not begun yet, for the one from before is still ending. *)

type running = { number : int;  (** each has another one *) pid : int option; status : Unix.process_status option  (** once it has ended *) }

val running : t -> running option
val said : t -> string
(** What the one that runs has written since this was asked last. What a server says when it is stopped nobody hears. *)

val stop : t -> unit
(** And no new one begins. *)
