(** What the rules of {!Fennec_dev.App_dune} make, each into the folder it is run in. A mistake in the files of the app is a [Failure] in words. *)

val names : Fennec_layout.Facts.side -> Fennec_layout.Model.t -> (string * string) list
(** [fennec.facts], [shared.ml], [paths.ml], and for the server [frames.ml] and [routes.made], each with what it says. *)

val write_names : Fennec_layout.Facts.side -> unit
(** The same of the app in this folder, into it. With it is told what [texts/] lacks. *)

val styles : ?wrong_in:(string -> string option) -> ?within:string -> Fennec_layout.App_files.t -> string
(** [styles.ml], the styles of all components and pages, and with [web/emails/] those that the mails are drawn with. What is wrong in one of them is a
    [Failure], told of the file in the folder [within] of the project. [wrong_in] is {!wrong_in} for whoever remembers what it said. *)

val wrong_in : string -> string option
(** What is wrong in a stylesheet. *)

val write_styles : unit -> unit

(** [dune.inc] with the rules for the scripts and stylesheets of the app in this folder. *)
val bundles : string -> unit

(** [web.path], where the server's side finds the folder that the browser's side has made. dune has no word for a file of another context: in
    its own build folder a path through [_build] is followed, and in another one, whose place is given here, the absolute one. *)
val web_path : string -> unit

val private_files : string -> unit
(** [fennec_private.ml]: the files of this folder, [private/], with all that is in them. *)

val texts : string -> unit
(** [fennec_translated.ml] of the server: what this folder, [texts/], says in each language. *)

val texts_in_pages : string -> unit
(** The same of the browser, where a page brings what it says. *)

val page_texts : string -> string -> string -> unit
(** [page_texts "shop" "texts" "shop.bc.js"] makes [shop.de.texts.js] and so on, with what this script says, or with everything if none is named. *)
