(** What stands in front of something that visitors do: [[@limit 5, 0.1]], so many at once and then so many a second for each of them, and
    [[@max_body 20_000_000]], so many bytes and no more. *)

open Ppxlib

(** Where it stands, how many at once, how many a second. A limit that says it in another way, or that would let nobody in, is an error. *)
val read : attributes -> (location * expression * expression) option

(** What counts for the function of this name, if its attributes have a limit. It stands in front of that, once. *)
val take : ?who:expression -> string -> attributes -> structure

(** Its name in the file: it gets the request and what to do. *)
val of_ : string -> string

(** [[@max_body 20 * 1024 * 1024]]: how many bytes. *)
val max_body : attributes -> expression option

(** Neither of them. *)
val without : attributes -> attributes

(** One that stands at anything but these is an error, since nobody would keep to it. *)
val refuse_elsewhere : but:string list -> structure -> unit
