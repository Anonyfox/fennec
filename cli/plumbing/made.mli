(** What the rules of {!Fennec_dev.App_dune} make, each into the folder it is run in. A mistake in the files of the app is a [Failure] in words. *)

(** [fennec.facts], [shared.ml], [paths.ml], and for the server [frames.ml] and [routes.made]. *)
val names : Fennec_layout.Facts.side -> unit

(** [styles.ml], the styles of all components and pages, and with [web/emails/] those that the mails are drawn with. *)
val styles : unit -> unit

(** [dune.inc] with the rules for the scripts and stylesheets of the app in this folder. *)
val bundles : string -> unit

(** [shop.entry.ml], what the script of each live app and page begins with: [fennec dev] compiles it itself when a page comes or goes. *)
val entries : unit -> unit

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
