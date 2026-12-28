(** What an app consists of, by its folders. *)

type kind =
  | Seen  (** a [view] alone: live, with the others of its app *)
  | Live  (** with a [load] that gives a [type t]: it answers its address, and has a script of its own, to which this [t] goes *)
  | Plain  (** with a [submit], or with a [load] of what stays on the server: it answers its address, and is HTML *)
  | Answered  (** a [.ml]: what it answers is for machines *)

(** A [layout.mlx] in a folder of an app, which stands within that of the app around the pages in this folder. *)
type layout = {
  part : string;  (** the address of the folder: ["/p/:pack"] *)
  within : string;  (** its file in the app *)
  asks : bool;  (** whether it says who may open what is in it *)
}

type page = {
  file : string;
  segments : Fur_tools.Routes.segment list;
  kind : kind;
  asks : bool;  (** whether it says itself who may open it, with [let access] *)
  layouts : layout list;  (** those between the layout of the app and this page, from the outside in *)
}

type app = {
  name : string;
  drawn : bool;  (** whether it has a [layout.mlx]. An app that only machines use has none: all it has is [.ml] files *)
  base : string;  (** [let base = "/p"] in its outermost layout, else [""] *)
  static : bool;  (** [let static = true] there: no script of its own *)
  not_found : bool;  (** whether there is a [not_found.mlx] *)
  error : bool;  (** whether there is an [error.mlx] *)
  asked : (string * Proof.t) list;  (** what its layouts ask, by their files, from the outside in *)
  pages : page list;  (** in the order in which they are asked *)
  style : bool;  (** whether there is a [style.css] *)
  script : string option;  (** [script.ts] or [script.js] *)
}

type t = {
  shared : (string * string) list;  (** the modules that all can name, each with its file *)
  apps : app list;
  theme : bool;  (** whether there is a [web/theme.css] *)
  icons : string list;  (** those that a browser asks for, of [public/] *)
  islands : string list;
  langs : string list;  (** the languages of [texts/], without the one that the code is written in *)
}

(** What a page is by what it has: a [load], a [submit], a [type t]. *)
val kind_of : loads:bool -> submits:bool -> crosses:bool -> kind

(** The file of an app that is shown when something goes wrong. It has no address. *)
val error : string

(** A mistake in the names of files is a [Failure] in words. *)
val of_tree : ?before:t * (string -> bool) -> App_files.t -> t
(** Of what was the same [before] nothing is asked again: the function says it of the folder of an app, ["web/apps/shop"], whose files have the same names and texts,
    and of [""], when outside of [web/apps/] nothing has come or gone. *)

(** Of the app in this folder. *)
val read : string -> t

(** The module of a file of the app, by its path in there, in the library of all pages: [Shop.Products.Id_]. *)
val module_ : app -> string -> string

(** The names of pages and their folders that are also those of something else, with what that is: [("Order", "Order")], [("List", "Stdlib.List")].
    Pages say them and mean the other, so [Shared] has them, and each page begins with it. *)
val covered : t -> (string * string) list

(** What the script of a page is called: ["shop__products__id_"], of the app [shop] and the file [products/id_.mlx]. *)
val name : string -> string -> string

(** The address of a [.ml] file, by the folder of its app and its path in there: [feed_xml.ml] is [/feed.xml]. *)
val address : string -> string -> Fur_tools.Routes.page
