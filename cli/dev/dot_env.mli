(** The file [.env] beside an app's [server.ml]: the settings of this one machine, such as the test key of a payment provider. The server and the
    console of development get them. Tests do not, not even one that starts a
    [fennec dev] of its own, so none of them can reach a real account; and a release reads no file.

    What stands in the real environment counts before it. *)

type t

val read : home:string -> t
(** [home] is the app's folder. Without a file there is nothing in it. *)

val for_app : t -> (string * string) list
(** What the app gets, without what the environment of this program says itself. *)

val mistakes : t -> string list
(** A sentence for each line that says nothing, and one if git would take the file. *)

val has_changed : t -> bool
(** The file has been written, made or removed since. *)
