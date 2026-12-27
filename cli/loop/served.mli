(** What a browser gets, long before dune has linked it: a web root of its own, which is dune's but for the files that a save has changed. *)

type t

val create : Side.places -> ask:(string list -> string) -> browser:Side.t -> t
(** From what lies in dune's folder after a build. [ask] is [dune rules] for some targets, and [browser] compiles the modules. *)

val questions : Side.places -> string list
(** What {!create} asks dune for. *)

val root : t -> string
(** The folder, for [FENNEC_WEB_ROOT]. *)

val knows : t -> string -> bool
(** Whether it can make something of a file that is no module: a stylesheet of an app, or one of [public/]. *)

val save : t -> string list -> unit
(** Such files have changed, are new or are gone. *)

val compiled : t -> string list -> unit
(** These modules are others than before, by their [.cmo] files. *)

val renamed : t -> unit
(** A page or an app has come or gone, or says something else of itself, and all is compiled. *)

val waiting : t -> Unix.file_descr list

type answer = {
  sources : string list;  (** the modules that say something else to a browser, by their files in the project *)
  scripts : (string * string list option) list;
      (** those that are others now, by the names of their apps. With the texts of all modules that a page which has the old one is to run, in this order, to have the new one; [None]: it has to be loaded again *)
  sheets : string list;  (** the same of stylesheets *)
  files : string list;  (** those of [public/] *)
  wrong : Side.wrong list;
  ms : float;
}

val step : t -> answer option
(** As {!Warm.step}. *)

val is_working : t -> bool

val agrees : t -> (string * bool) list
(** Dune has built it all: each file that was made here, and whether its own says the same. From then on its own count. *)
