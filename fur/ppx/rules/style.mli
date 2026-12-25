(** The styles that stand in a component's file. *)

open Ppxlib

(** The scope of the file's styles, if it has some, and the file without them. {!Fur_tools.Styles} finds the same scope for the
    stylesheet. *)
val take : structure -> string option * structure
