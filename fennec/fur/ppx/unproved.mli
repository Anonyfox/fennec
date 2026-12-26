(** The warning at the save for a function that is given an id by the browser, though no [access] has looked at it, and that is not told who asks:
    whoever has signed in gets every order by its number. A function that takes what is proved may look itself, so nothing is said of it. *)

open Ppxlib
open Fennec_layout

(** What the [access] of this file asks. *)
val asked : structure -> Proof.t option

(** What one of these functions gets that could be somebody else's.
    @param within the parts of the address, which it may name without asking for them *)
type taker = { name : string; run : expression; within : string list }

(** Those of these names that the file has. *)
val takers : ?within:string list -> string list -> structure -> taker list

(** Its [let%action]s. *)
val actions : within:string list -> structure -> taker list

(** A floating attribute for each warning, to stand at the end of the file.
    @param before what is asked before the [access] of this file *)
val warnings : before:Proof.t list -> structure -> taker list -> structure
