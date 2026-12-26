(** [let access = …] of a page, a layout or an address: who may open it. It is the server's alone. *)

open Ppxlib

(** The file without it, and what the server has instead: [access] with the words of [Fennec.Who] at hand, and [guard], which asks it for a
    request. Without an [access], [guard] lets anybody in.
    @param at the parts of this address that change, which [access] may ask for by their names *)
val take : at:string list -> structure -> structure * structure

(** The names in front of it in the file that it uses: a page that is only drawn makes them anew each time, after the question. *)
val made_later : structure -> string list
