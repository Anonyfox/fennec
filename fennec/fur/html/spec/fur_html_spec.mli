(** The typed-HTML element table: the single source of truth for the [.mlx] element surface. The fur
    ppx lowers JSX to [Fur.h] from it (validating attributes at compile time); [Fur_html] is rendered
    from it. *)

(** What the value of an attribute is in OCaml, and how it is written out. *)
type kind =
  | Str  (** a string value *)
  | Int  (** an [int], rendered decimal *)
  | Num  (** an SVG number or length: an [int], a [float] or a [string] (["50%"]), rendered by [Fur.num] *)
  | Bool  (** present ([name="name"]) when true, absent when false *)
  | Booleanish  (** an enumerated true/false attribute, always written out: ["true"] or ["false"] ([draggable]) *)
  | Event  (** a [unit -> unit] handler for the DOM event [name] *)

(** An attribute, or an event of the DOM. *)
type attr = { label : string;  (** the OCaml label ([className], [type_], [onClick]) *) name : string;  (** the HTML name / event *) kind : kind }

(** An element, with what it has besides {!globals} and {!events}. *)
type element = { tag : string; void : bool;  (** takes no children *) own : attr list  (** its own attributes, after the globals + events *) }

(** What every element takes: [id], [class], [style] … *)
val globals : attr list

(** The events that every element can hear: [onClick], [onInput] … *)
val events : attr list

(** The elements of HTML. *)
val elements : element list

(** The SVG elements ([svg], [g], [path], [rect], [text] …): created in the SVG namespace by the
    reconciler; [Fur_html] names their functions [svg_<tag>] (except [svg] itself), since [text], [use]
    and [set] would shadow everyday names. *)
val svg_elements : element list

(** Whether a tag is one of {!svg_elements}. *)
val is_svg : string -> bool

(** An element of either table, by tag. *)
val find : string -> element option

(** Every attribute [e] accepts, in render order: globals, events, its own. *)
val attrs : element -> attr list
