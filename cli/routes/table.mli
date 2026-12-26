(** Every address of an app, its file, who may open it, and what happens there; then what its components do on the server, its methods and its
    publications. An address with a part that no [access] looks at is marked: the file itself has to. *)

(** Of the app in this folder. A mistake in the names of files is a [Failure] in words. *)
val of_app : Tty.t -> string -> string

(** The pages of this app whose code somebody gets who may not open them, each with who that is, in words. The pages that a live app draws are one script. *)
val carried : string -> string list
