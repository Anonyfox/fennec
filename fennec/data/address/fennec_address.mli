(** The one database knob, [MONGO_URL]: [:memory:], [burrow:///abs/path] or [mongodb://…], as {!Burrow_core.Url} has them. *)

val variable : string
(** ["MONGO_URL"] *)

val memory : string
(** [":memory:"] *)

val default_db : string
(** ["fennec"], for a [mongodb://] address without a database. [FENNEC_DB] overrides it. *)

type t = Missing of string  (** and what to do about it *) | At of Burrow_core.Url.t

val current : unit -> t
val is_set : unit -> bool

val mistake : unit -> string option
(** What is wrong with the address, if there is one that does not work. *)
