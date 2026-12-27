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

(** A program that makes files out of the whole app. *)
type maker = {
  mode : string;  (** of [fennec app-files] *)
  on : string;  (** the context *)
  makes : (string * string) list;  (** each file, and where it goes *)
  reads : string option -> string -> string;  (** what it takes from a file that says this, or that is not there *)
}

val makers : maker list

val facts : string
(** The one of the files made that the ppx reads. *)

val concerns : before:string -> now:string -> string -> bool
(** Whether this file is another to the ppx when the facts are. *)

val read_by_makers : string list
(** The folders that they look into. *)
