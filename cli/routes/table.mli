(** Every address of an app, its file, who may open it, and what happens there; then what its components do on the server, its methods and its
    publications. An address with a part that no [access] looks at is marked: the file itself has to. *)

(** Of the app in this folder. A mistake in the names of files is a [Failure] in words. *)
val of_app : Tty.t -> string -> string
