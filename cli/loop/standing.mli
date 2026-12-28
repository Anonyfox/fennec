(** Programs of a build that are started once and called for every save, by {!Fur_copies}: [fur], and the preprocessor that dune has made for the app, which knows what [ocamldep] does too; and the compiler of the
    project, which is made for that where the app is.

    Starting them took longer than all that is done after a save. They do exactly what they do when they are started, and a call of which nothing is heard is made in that way. *)

type t

val create : ?folder:string -> unit -> t
(** What has to be made is made in this folder, and is there the next time. *)

val begin_ : t -> string -> unit
(** This program, by its whole path, will be called. *)

val call : t -> folder:string -> settings:(string * string) list -> ?output:string -> string list -> Unix.file_descr option
(** The words with the program first, as they would be run in that folder. [None]: it is to be run. One that has become another file is started anew. *)

val not_listed : string
(** The setting that names folders, a line for each, which the compiler is given with [-I] and does not have to list: the one that stands by looks for each module there when it is meant. Any
    other compiler does as ever. Many files can change in such a folder meanwhile. *)

val names : string
(** The setting that names a file into which the preprocessor writes which modules are named in what it has made. One that knows nothing of it writes none, and they are asked for as ever. *)

val close : t -> unit
