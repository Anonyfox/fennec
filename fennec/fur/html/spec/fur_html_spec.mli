(** The typed-HTML element table: the single source of truth for the [.mlx] element surface. The fur
    ppx lowers JSX to [Fur.h] from it (validating attributes at compile time); [Fur_html] is rendered
    from it. *)

type kind =
  | Str  (** a string value *)
  | Int  (** an [int], rendered decimal *)
  | Bool  (** present ([name="name"]) when true, absent when false *)
  | Booleanish  (** an enumerated true/false attribute, always written out: ["true"] or ["false"] ([draggable]) *)
  | Event  (** a [unit -> unit] handler for the DOM event [name] *)

type attr = { label : string;  (** the OCaml label ([className], [type_], [onClick]) *) name : string;  (** the HTML name / event *) kind : kind }

type element = { tag : string; void : bool;  (** takes no children *) own : attr list  (** its own attributes, after the globals + events *) }

val globals : attr list
val events : attr list
val elements : element list
val find : string -> element option

(** Every attribute [e] accepts, in render order: globals, events, its own. *)
val attrs : element -> attr list
