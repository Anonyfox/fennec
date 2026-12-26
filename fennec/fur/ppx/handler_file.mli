(** A page with a [load], [web/apps/shop/greet.mlx]: a payload [type t] and its [codec], a [view] of it for both
    sides, and [load : Conn.t -> t outcome] for the server. Its name is that of the payload in the page.

    The server's copy gets [serve], which loads, renders and answers in the frame of its app, and the browser's gets [boot], which takes the page over with
    the payload that came along. *)

open Ppxlib

val lower : browser:bool -> chrome:Chrome.t -> structure -> structure
