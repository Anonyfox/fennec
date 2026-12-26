(** What runs by itself when a server starts: a file of [migrations/], and one of [seed/]. *)

open Ppxlib

val migration : file:string -> structure -> structure
(** It has one [let%migration], whose name is the file's, or any number of [let%ensure]. *)

val seed : file:string -> structure -> structure
(** It has [let seed () = …], which is registered. *)

val refuse_elsewhere : structure -> unit
