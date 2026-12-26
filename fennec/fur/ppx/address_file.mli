(** A [.ml] file of an app is an address for machines: JSON, a feed, a download, a webhook. It says what happens for a method of HTTP,
    [let get conn = Conn.json conn …], [let delete ~id conn = …]; what is labelled is a part of the address. The comment for the docs above
    such a function is what an API says of it. *)

open Ppxlib

(** The part of this address with that name, out of [conn]. One that the address does not have is told, to the author of [of_]. *)
val part : at:string list -> of_:string -> string * location -> expression

(** With [serve], what it answers. *)
val lower : at:string list -> structure -> structure
