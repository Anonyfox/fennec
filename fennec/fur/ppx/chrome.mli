(** What is around a page: the document of its app, the styles in it and the layout, each a path as [Frames.shop]. *)

open Ppxlib

type t = {
  template : string;
  styles : string;
  layout : string option;
  lost : string option;  (** the page of the app for what is not there *)
  script : string;  (** the address of the page's own script *)
}

(** [let serve conn = …] with this answer, in which [conn] and [frame] are at hand. The [let template], [let styles] and [let missing] of the file
    itself, the page of what is not there, come first. *)
val answering : t -> structure -> expression -> structure_item
