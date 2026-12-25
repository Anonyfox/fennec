(** What the other parts ask of a piece of code. *)

open Ppxlib

(** [List.map] for the name [List.map]. *)
val ident : expression -> string option

(** The name of the function that is called here. *)
val head : expression -> string option

(** Whether it was written as an element, [<p>…</p>]. *)
val is_jsx : expression -> bool

(** What stands in a list that is written out. *)
val elements : expression -> expression list option

(** The name that a pattern gives, if it is just that, also with its type. *)
val bound : pattern -> string option

val binds : string -> value_binding -> bool

(** Whether an item is the [let] of this name. *)
val defines : string -> structure_item -> bool

(** Changes each [let] of a file. *)
val map_bindings : (value_binding -> value_binding) -> structure -> structure

(** An attribute with a text, as [[@ocaml.warning "-26"]] and [[@ocaml.ppwarning "…"]] are. *)
val warning : loc:location -> string -> string -> attribute

(** Where the file is, as its author sees it, also after the [.mlx] was read. [""] if nobody knows. *)
val file : structure -> string

(** [add_note] for [web/methods/add_note.mlx]. *)
val name_of_file : structure -> string
