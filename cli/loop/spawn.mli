(** A program that runs beside this one, and says on one line what it has to say. *)

type t = { pid : int; ear : Unix.file_descr  (** what it says on stderr; at an end when it has ended *) }

val start : folder:string -> settings:(string * string) list -> ?input:Unix.file_descr -> ?output:string -> string list -> t
(** In this folder, with [settings] added to the environment. It reads [input], or nothing. What it prints goes into the file [output], or nowhere. *)

val reap : t -> Unix.process_status
val kill : t -> unit
(** And waits for its end. *)
