(** The one database knob, [MONGO_URL]: [:memory:], [burrow:///abs/path] or [mongodb://…], as {!Burrow_core.Url} has them. *)

val variable : string
(** ["MONGO_URL"] *)

val memory : string
(** [":memory:"] *)

val default_db : string
(** ["fennec"], for a [mongodb://] address without a database. [FENNEC_DB] overrides it. *)

val on_disk : ?port:int -> string -> string
(** The address of the database in a folder, given by its absolute path, with a port for mongosh if one is given.
    {[ on_disk ~port:27017 "/home/me/100% sand/db/main" = "burrow://localhost:27017/home/me/100%25 sand/db/main" ]} *)

(** Where the app's database is, or why there is none: the variable is not set, or its address has a mistake. *)
type t = Missing of string  (** and what to do about it *) | At of Burrow_core.Url.t

val current : unit -> t
(** What the variable says at this moment. *)

val is_set : unit -> bool
(** Whether there is an address at all; an empty one is none. *)

val mistake : unit -> string option
(** What is wrong with the address, if there is one that does not work. *)
