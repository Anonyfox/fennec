(** What is around every page of web/handlers/: the document of the app and the styles in it, each a path as [Default.make], or [""]. *)

open Ppxlib

type t = { template : string; styles : string; script : string  (** the address of the page's own script *) }

val none : t

(** The arguments [~styles], [~template] and [~missing] for the [serve] of a file. Its own [let template], [let styles] and
    [let missing], the page of what is not there, come first. *)
val arguments : t -> structure -> (arg_label * expression) list
