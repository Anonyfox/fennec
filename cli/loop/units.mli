(** What js_of_ocaml makes, as the text of each module: in the script of a library, of one module, and in one that a page loads. They are the same word for word in all
    three, so a page gets a changed module without being linked. *)

type t = {
  name : string;  (** as OCaml calls it: [Card], [Pages__Shop__Index] *)
  needs : string list;
  shape : string;  (** what those that use it are compiled with: which of its values are functions, and of how many arguments *)
  text : string;  (** as it is in a page *)
}

val read : string -> string * t list
(** The script of a library or of a module: what comes before the first one, and all of them. *)

val archive : string * t list -> string
(** The way back. *)

val shapes : t list -> string
(** A file of these shapes, for [--load-shape]. *)

(** The script of a page. *)
type page

val page : string -> page
val script : page -> string

val names : page -> string list
(** Its modules in the order in which they run, those of all packages among them. *)

val find : page -> string -> string option
(** The text of this one. *)

val put : page -> t -> bool
(** This one instead of what the page has by its name. [false], and nothing has changed: it is not there, or needs something that does not run before it, so the page has to be linked. *)

val link_again : page -> libraries:t list list -> is_gone:(string -> bool) -> entry:t -> page option
(** With another last module, the one that starts the page: what is in it then of the app's [libraries], each in its own order, and nothing of the modules that are no longer there. [None]: it needs something of a package that it does not have yet, so js_of_ocaml has to link it. *)
