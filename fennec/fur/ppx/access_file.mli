(** [let access = …] of a page, a layout or an address: who may open it. It is the server's alone. *)

open Ppxlib

(** The file without it, and what the server has instead: [access] with the words of [Fennec.Who] at hand, and [guard], which asks it for a
    request. {!proved} is what it returned. Without an [access], [guard] lets anybody in.
    @param at the parts of this address that change, which [access] may ask for by their names *)
val take : at:string list -> structure -> structure * structure

(** The same where each part comes from somewhere else, for a name and where it is asked for: of a component it stands in the link of an action. *)
val take_with : part:(string * location -> expression) -> structure -> structure * structure

val find : structure -> structure_item option

(** Its one binding, or an error that says how it is written. *)
val binding : structure_item -> value_binding

(** Whether it is [opened …], and the function without that. *)
val without_opened : expression -> bool * expression

(** The parts that [access] asks for, each with how it is written there. *)
val asks_for : structure -> (string * pattern) list

(** The [access] of a method or a publication, which has no request: what the server has instead of it, and the question itself. *)
val of_the_wire : part:(string * location -> expression) -> structure_item -> structure * expression

(** What [access] has proved for the request [conn], [()] where that is nothing. For what stands behind it in the file. *)
val proved : expression

(** The name that it has in the file. *)
val proof : string

(** For a function of what is proved: the same one, which knows its type. *)
val typed : expression

(** The names in front of it in the file that it uses: a page that is only drawn makes them anew each time, after the question. *)
val made_later : structure -> string list

(** The same for another item of the file. *)
val made_before : structure_item -> structure -> string list
