(** The server of an app that is being worked on: always one, and a new one after each change.

    An app can have thousands of modules, and a change concerns a few. So all others are loaded once, by a parent of their own ({!Forks.further}), and a new server
    loads those few. When a change is in a part that nobody has worked on lately there is no such parent yet: it is made while the server from before still answers. *)

type t

val create : Forks.t -> t

val listen : t -> Unix.file_descr list -> unit
(** At the places of these sockets, for the servers from then on: see {!Forks.listen}. *)

val changed : t -> string list -> unit
(** These modules, by their [.cmo] files, are not what they were, or are gone. *)

(** What a server is made of. *)
type app = {
  folder : string;
  settings : (string * string) list;  (** when others come, everything is loaded again, for a module may have read them *)
  its_own : (string * string) list;  (** those of this server alone, that nothing reads before it starts *)
  files : string list;  (** all that it loads, in their order *)
  settled : working_on:string list -> string list;  (** those of [files] that these have no effect on *)
}

val start : t -> app -> unit
(** This one instead of what there is. When it is said again before it has begun, the last word counts. *)

val waiting : t -> Unix.file_descr list
val step : t -> unit

val is_starting : t -> bool
(** The new one has not begun yet: the one from before serves until then. *)

type running = { number : int;  (** each has another one *) pid : int option; status : Unix.process_status option  (** once it has ended *) }

val running : t -> running option
val said : t -> string
(** What the one that runs has written since this was asked last. What a server says when it is stopped nobody hears. *)

val stop : t -> unit
(** And no new one begins. *)

val close : t -> unit
