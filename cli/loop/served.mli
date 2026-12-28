(** What a browser gets, long before dune has linked it: a web root of its own, which is dune's but for the files that a save has changed. *)

type t

val create : Side.places -> standing:Standing.t -> picture:Picture.t -> scripts:string list -> is_built:bool -> ask:(string list -> string) -> browser:Side.t -> t
(** From what lies in dune's folder. [ask] is [dune rules] for some targets, and [browser] compiles the modules. Not [is_built]: see {!Side.create}; the [scripts] are those that there are to be. *)

val scripts_there : Side.places -> string list
(** The scripts that dune has made: one of each app, of each page that has its own, and of the islands. An app that has none is made on the server only. *)

val questions : Side.places -> scripts:string list -> is_there:(string -> bool) -> string list
(** What {!create} asks dune for. [is_there]: whether the app has this library, of those in {!Shape.libraries}. *)

val is_built : Side.places -> string -> bool
(** Whether dune has made a script of this library. *)

val are_linked : Side.places -> scripts:string list -> string -> string -> bool
(** Whether this library is in one of the scripts, by what dune has said to {!questions}. *)

val is_unmade : t -> bool
(** Nothing is made of the modules yet, so {!compiled} is to be called once all of them are compiled. *)

val root : t -> string
(** The folder, for [FENNEC_WEB_ROOT]. *)

val knows : t -> string -> bool
(** Whether it can make something of a file that is no module: a stylesheet of an app, or one of [public/]. *)

val save : t -> string list -> unit
(** Such files have changed, are new or are gone. *)

val compiled : t -> string list -> unit
(** These modules are others than before, by their [.cmo] files. *)

val renamed : t -> unit
(** A page or an app has come or gone, or says something else of itself, and all of the browser's side is compiled. *)

val close : t -> unit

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

val agrees : t -> (string * Side.verdict) list
(** Dune has built it all: each file that was made here or that dune has made anew, and whether both say the same. From then on dune's count. *)

val is_same_script : string -> string -> bool
(** Whether two scripts do the same: one may have modules that nothing uses any more, and lines are counted otherwise. *)
