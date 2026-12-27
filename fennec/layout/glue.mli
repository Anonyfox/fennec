(** What is made of the files of an app. Of their names, mostly, so that a save changes it rarely: then nothing behind it is made again. *)

(** [shared.ml]: what a page has to find although it is covered ({!Model.covered}). *)
val shared : Facts.side -> Model.t -> string

(** [paths.ml]: a function for each address, [Paths.Shop.products_id ~id], for all that link to it. *)
val paths : Model.t -> string

(** [frames.ml], on the server: the document around the pages of each app, [Frames.shop]. *)
val frames : Model.t -> string

(** [routes.ml], on the server: each app with where its pages are, [Routes.shop]. What [server.ml] calls so. *)
val routes : Model.t -> string

(** Its interface: a value for each app. *)
val routes_interface : Model.t -> string

(** The stylesheet of an app in one piece, by the path from there to [web/]: the theme below, then the frame. *)
val style : to_web:string -> Model.t -> Model.app -> string

(** The [dune] with the scripts and stylesheets of all apps, each in a rule of its own, for a folder two below the app. *)
val bundles : Model.t -> string

(** What the scripts of all live apps and pages, and that of the islands, begin with, by the name of each. *)
val entries : Model.t -> (string * string) list
