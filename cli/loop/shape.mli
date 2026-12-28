(** What an app is to the compiler: which library of [.fennec/app.dune] a file belongs to, and what is made of the files as a whole. All paths are
    those in the app. *)

(** Where the modules of a library are, compiled. *)
type library = { objects : string; server_only : bool }

val libraries : library list

val server : string
(** The folder of the server's own modules. Those are no library: they are the program. *)

val place : string -> Modules.about option
(** The module of a file, whether it is there or not. [None]: it is none of the app's, or a part of it that [fennec] leaves to dune, as its tests of the
    running program are. *)

val folder : objects:string -> string list -> Modules.about
(** The module that stands for a folder, by the folders around it and itself. *)

val folder_text : Modules.about -> (string * string) list -> string
(** What dune writes into it: what each module in there is called, and what its files are called. *)

val others_in : before:string -> now:string -> string list
(** The names that say something else in one of these texts than in the other. *)

(** What makes files out of the whole app. *)
type maker = {
  mode : string;  (** what [fennec app-files] calls it for dune *)
  on : string;  (** the context *)
  goes_to : string -> string;  (** where the file is that it calls so *)
  reads : string option -> string -> string;  (** what it takes from a file that says this, or that is not there *)
  make : Picture.t -> (string * string) list;  (** the files with what they say. What is wrong in the app is a [Failure] *)
}

val makers : maker list

val made : string list
(** All that they make. *)

val made_by_dune : string list
(** The sources that dune's rules write, and none of these. *)

val facts : string
(** The one of the files made that the ppx reads. *)

val concerns : before:Fennec_layout.Facts.t -> now:Fennec_layout.Facts.t -> string -> text:(unit -> string) -> bool
(** Whether this file, which says this, is another to the ppx when the facts are. *)
