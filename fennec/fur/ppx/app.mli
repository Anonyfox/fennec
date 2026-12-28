(** The app that a file belongs to, and what every file of it has in front. *)

open Ppxlib

(** The folder of the app, and the path of this file in there. That there is none is an error: without it nobody would know what is only the
    server's. *)
val locate : loc:location -> string -> string * string list

(** For which side the files of this folder are compiled. *)
val side : string -> Fennec_layout.Facts.side

(** What a page has to know of the whole app. It is made anew when any file of the app changes, so nothing but a page asks for it: a component
    would wait for it with every edit. *)
val is_unseen : string -> string list -> bool
(** Whether this component, by its path in the app of this folder, is one that the browser does not get, {!Fennec_layout.Reached}. *)

val facts : string -> Fennec_layout.Facts.t

(** The file with Fur opened, as those of [web/] have it. *)
val open_fur : structure -> structure

(** {!Fennec_pulse_sift_ppx_rules.App_names.open_} for a page. A page may be called like one of those names, since nobody says the name of a page. *)
val open_names : structure -> structure

(** A file whose name means something of Fennec's where it is needed is an error. Nobody says the name of a page, so that can have any. *)
val refuse_a_name_in_reach : loc:location -> structure -> unit

(** A page with the names that pages or their folders would cover. *)
val uncover : Fennec_layout.Facts.t -> structure -> structure

(** The outermost layout without [base] and [static], which the rules have read, and [lang]. *)
val settings : structure -> structure

val lang : structure -> structure_item
(** What it says of its language with [let lang = "de"], as a question that the server asks: [let lang () = …]. *)

val here : app:string -> file:string -> [ `Shows | `Serves | `Answers | `Frames | `Explains ] -> structure
(** The line at its end with which a file of an app says what it is, {!Fennec.Of_files.here}, for the program that is loaded with it. *)

(** An interface, which is empty where its module is. *)
val interface : signature -> signature
