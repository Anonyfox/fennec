(** What the ppx has to know of the whole app while it has one file. *)

(** The two texts that are made of one app. *)
type side = On_the_server | In_the_browser

type t = {
  static : string list;  (** the apps without a script *)
  live : string list;  (** the pages with a script of their own, {!Model.Live} *)
  plain : string list;  (** those that answer with HTML alone, {!Model.Plain} *)
  names : string list;  (** {!Model.covered} *)
  asks : (string * Proof.t) list;  (** what each layout asks, by its file: ["shop/p/pack_/layout.mlx"] *)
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

(** What of all this the ppx asks for when it has this page. As long as it is the same, so is what becomes of the page. *)
val about : t -> page:string -> string

(** Whether the tree of a page has what was read of its text. The error says how to write it. *)
val agree : t -> page:string -> loads:bool -> submits:bool -> crosses:bool -> (unit, string) result
