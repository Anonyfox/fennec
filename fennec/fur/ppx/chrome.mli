(** What is around a page: the document of its app and the styles in it, each a path as [Frames.shop]. *)

open Ppxlib

type t = { template : string; styles : string; script : string  (** the address of the page's own script *) }

(** The arguments [~styles], [~template] and [~missing] for the [serve] of a file. Its own [let template], [let styles] and
    [let missing], the page of what is not there, come first. *)
val arguments : t -> structure -> (arg_label * expression) list
