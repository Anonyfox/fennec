(** Programs of a build that are started once and called for every save, by {!Fur_copies}: [fur], and the preprocessor that dune has made for the app, which knows what [ocamldep] does too.

    Starting them took longer than all that is done after a save. They do exactly what they do when they are started, and a call of which nothing is heard is made in that way. *)

type t

val create : unit -> t

val begin_ : t -> string -> unit
(** This program, by its whole path, will be called. *)

val call : t -> folder:string -> settings:(string * string) list -> ?output:string -> string list -> Unix.file_descr option
(** The words with the program first, as they would be run in that folder. [None]: it is to be run. One that has become another file is started anew. *)

val close : t -> unit
