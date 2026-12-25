(** A file of web/handlers/ with a [submit], [web/handlers/contact.mlx]: a payload [type t] and its [codec], a [view] of the form,
    and [submit : Conn.t -> t -> outcome]. All of it is rendered on the server and nothing goes to the browser.

    The file gets [get], [post] and [serve]. Input that is not valid shows the form again, with what was typed and what is wrong
    beside each field. A record that is not there is a 404 in the same chrome. *)

open Ppxlib

(** The document around every form of a folder and the styles in it, each a path as [Default.make], or [""]. A file that has a
    [let template] or [let styles] of its own uses that. *)
type chrome = { template : string; styles : string }

val lower : browser:bool -> chrome:chrome -> structure -> structure
