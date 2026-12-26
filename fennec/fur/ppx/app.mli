(** The app that a file belongs to, and what every file of it has in front. *)

open Ppxlib

(** The folder of the app, and the path of this file in there. That there is none is an error: without it nobody would know what is only the
    server's. *)
val locate : loc:location -> string -> string * string list

(** What is known of the app, read once for all files that this process has. *)
val facts : string -> Fennec_layout.Facts.t

(** The file with Fur opened, as those of [web/] have it. *)
val open_fur : structure -> structure

(** {!Fennec_pulse_sift_ppx_rules.App_names.open_} for a page. A page may be called like one of those names, since nobody says the name of a page. *)
val open_names : structure -> structure

(** A page with the names that pages or their folders would cover. *)
val uncover : Fennec_layout.Facts.t -> structure -> structure

(** The outermost layout without [base] and [static], which the rules have read, and with [lang] as what it does. *)
val settings : structure -> structure

(** An interface, which is empty where its module is. *)
val interface : signature -> signature
