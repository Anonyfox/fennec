(** [.fennec/app.dune]: the rules of an app, the same text in every one of them. An app's own [dune] includes it and says which packages the
    app uses, so nobody has to know what stands here.

    The app is built twice, by the two contexts of [dune-workspace]: [default] is the server, [browser] what pages bring along. In the second
    one the ppx empties what is only the server's. *)

(** Where it lies in an app. *)
val path : string

val text : string

(** The libraries of Fennec that an app has on its server. *)
val framework : string list

(** Writes it into the app of this folder, if it is another one there. Says whether it was. *)
val renew : string -> bool

(** The same for the app that this folder is in, if it is in one. *)
val renew_around : root:string -> string -> unit

(** Whether the [dune] of this folder includes it, which makes the folder an app. *)
val includes_it : string -> bool
