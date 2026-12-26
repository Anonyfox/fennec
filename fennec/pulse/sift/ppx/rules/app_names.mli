(** The names that every file of an app has in front of it: {!Fennec_names}. *)

open Ppxlib

(** The file with them opened. A file that is called like one of them could never be reached, so that is an error. *)
val open_ : structure -> structure

val open_intf : signature -> signature
