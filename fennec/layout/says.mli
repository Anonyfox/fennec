(** What a file says at the beginning of a line, for whoever has to know it before the file is compiled. The ppx compares it with the tree
    of the file ({!Facts.agree}), so a guess that is wrong is an error and never a surprise. *)

(** Whether it has [let name]. *)
val has : string -> name:string -> bool

(** Whether it has a [type t]. *)
val defines_t : string -> bool

(** What {!Model} asks of every page and component. *)
type page = { loads : bool; submits : bool; crosses : bool;  (** has a [type t] *) asks : bool; is_island : bool }

val page : string -> page

(** The text of [let name = "…"]. *)
val text : string -> name:string -> string option

(** The labels of the parameters of [let name ~a ~(b : t) () = …], and what stands behind the [=], in one line. *)
val function_ : string -> name:string -> (string list * string) option

(** The modules that a text names, each once: [Card] of [<Card />], [Card.make], [open Card] and [module C = Card]. What only looks like one in a
    text or in a comment that is not closed can be among them, and none is missing. *)
val names : string -> string list

(** Only of its types, and of the modules that it defines or opens. *)
val names_of_types : string -> string list

(** What {!Model.read} takes from a page or a layout. As long as this is the same, the app is. *)
val outline : string -> string

(** The actions of a page or a component, [let%action name ~a …], each with its labels. *)
val actions : string -> (string * string list) list
