(** The files of an app as the last save has left them, in memory: what is made of all of them is made without a look at the disk. *)

type t

val create : root:string -> home:string -> t
(** Of the app in the folder [home] of the project. *)

val home : t -> string

val looked_at : string list
(** The folders of an app that are in it. *)

val put : t -> string -> string option -> unit
(** This file of the app says this now, or is gone. *)

val tree : t -> Fennec_layout.App_files.t

val model : t -> Fennec_layout.Model.t
(** @raise Failure as {!Fennec_layout.Model.of_tree} *)
