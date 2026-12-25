(** A file of web/methods/, [web/methods/add_note.mlx]: a function of the same name that the server runs and the browser calls.

    {[
      let add_note (text : string) : Note.t = Note.create { Note.id = ""; text }
      let%authorize add_note _ = Pulse.signed_in ()                               (* may this caller? *)
      let%optimistic add_note text = Note.create { Note.id = ""; text }           (* what the page shows meanwhile *)
    ]}

    It becomes one [Pulse.method_], with what goes over the wire read from the types. A call of [Pulse.method_] that is written
    by hand is fine as well. Anything else is an error, since nobody could say which part of it is the server's. *)

open Ppxlib

(** The part of [Pulse.method_] that is the server's. *)
val by_hand : Fur_ppx_rules.For_the_server.part

val lower : structure -> structure
