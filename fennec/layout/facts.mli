(** What the ppx has to know of the whole app while it has one file. *)

(** The two texts that are made of one app. *)
type side = On_the_server | In_the_browser

(** What {!Glue.paths} has a function for. *)
type address = {
  app : string;  (** as [Paths] says it: [Shop] *)
  name : string;  (** [products_id] *)
  base : string;
  pattern : string;  (** [/products/:id] *)
  holes : (string * string) list;  (** the parts that change, each with the argument for it *)
}

val addresses : Model.t -> address list

type t = {
  static : string list;  (** the apps without a script *)
  live : string list;  (** the pages with a script of their own, {!Model.Live} *)
  plain : string list;  (** those that answer with HTML alone, {!Model.Plain} *)
  names : string list;  (** {!Model.covered} *)
  asks : (string * Proof.t) list;  (** what each layout asks, by its file: ["shop/p/pack_/layout.mlx"] *)
  addresses : address list;
}

val file : string

(** The side alone. It lies in the folder of the app, and by that the ppx finds the app. *)
val side_file : string

val side_of : string -> side
val of_model : Model.t -> t
val to_string : t -> string
val of_string : string -> t

(** The app of a file and its path in there, by the nearest folder above it with a {!side_file}. *)
val locate : string -> (string * string list) option

(** What is asked before this page or this layout, from the outside in. *)
val before : t -> page:string -> Proof.t list

(** Whether a page that says this text becomes another one through the ppx with the new facts. All that they have in common is looked at once for all pages. *)
val concerns : before:t -> now:t -> page:string -> text:(unit -> string) -> bool

(** Whether the tree of a page has what was read of its text. The error says how to write it. *)
val agree : t -> page:string -> loads:bool -> submits:bool -> crosses:bool -> (unit, string) result
