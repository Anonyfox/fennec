(** A file of web/handlers/ with a [submit], [web/handlers/contact.mlx]: a payload [type t] and its [codec], a [view] of the form,
    and [submit : Conn.t -> t -> outcome]. All of it is rendered on the server and nothing goes to the browser.

    The file gets [serve], which is [Form.serve] with all of that. Input that is not valid shows the form again, with what was typed and what is wrong
    beside each field. A record that is not there is a 404 in the same chrome. *)

open Ppxlib

val lower : browser:bool -> chrome:Chrome.t -> structure -> structure
