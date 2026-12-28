(** One side of an app, compiled by [fennec] itself: a folder with all of its modules as dune has made them, and with each save those that it
    concerns, made by dune's own commands. Nothing of dune's is written to. *)

type t

(** Where things are. *)
type places = {
  root : string;  (** the project *)
  home : string;  (** the app in it, [""] when it is all of it *)
  dune : string;  (** dune's build folder, with a folder for each side in it *)
  own : string;  (** the same for what is made here *)
  rules : string;  (** the one that dune names when it is asked for its rules *)
  fennec : string;  (** the program that makes files of the whole app *)
}

type task
type pool = (string * task) Pool.t

val create : places -> picture:Picture.t -> context:string -> is_there:(string -> bool) -> is_built:bool -> known:string -> ask:(string list -> string) -> pool:pool -> t
(** From what lies in dune's folder. [ask] is [dune rules] for some targets, and [known] what it has said of others: it takes a second, so nothing is asked that is known.
    @raise Failure when the app is not made as Fennec makes one

    [is_there]: whether dune builds this library on this side. An app whose pages have no script has none for the browser, and what lies there is from a time when it had. Such a side knows every
    file and never has anything to do.

    Not [is_built]: dune has made what the app stands on and nothing of the app itself, and all of it is to be compiled here, as after a save of every file that there is. *)

val questions : Picture.t -> root:string -> home:string -> string list
(** What {!create} will ask dune for, both sides together, when nothing of the app is built. *)

val has_files : Picture.t -> string -> bool
(** Whether the app has any for this library of {!Shape.libraries}. *)

type change = string * string option
(** A file by its path in the project, with what it says now, or [None] when it is gone. *)

val knows : t -> change -> bool
(** Whether this side can go on from here by itself. A file can be new; but it has to be of a kind that the app had when this began. *)

val save : t -> change list -> unit
(** All of one save, which the picture has already. *)

val step : t -> unit
(** Starts what can start. To be called after {!save} and after {!heard}. *)

val heard : t -> task -> Pool.ending -> unit
val is_done : t -> bool

(** What is wrong with a module, in the compiler's words. *)
type wrong = { file : string; said : string }

val wrong : t -> wrong list

val warned : t -> wrong list
(** What the compiler has said of modules that it accepted, since somebody asked last. *)

val made : t -> Modules.about list
(** Those that were compiled since the last time that somebody asked. *)

val compiled : t -> Modules.about -> string
(** Where its [.cmo] is. *)

val modules : t -> Modules.t

val in_order : t -> objects:string -> Modules.id list
(** See {!Program.in_order}. *)

val libraries : t -> string list
(** Those that it has, by their folders of compiled modules. *)

val steps : t -> int * int
(** How many modules are compiled, of all. *)

val is_renamed : t -> bool
(** Whether the pages and apps are others, or say something else of themselves, than when somebody asked last. *)

type verdict = Same  (** byte for byte *) | Same_meaning  (** but for how OCaml has numbered things, and the digests that follow from it. With those of before it cannot be linked *) | Another

val agrees : t -> missed:string list -> (string * verdict) list
(** To be asked once dune has built the files as they are, [missed] among them, which {!save} was not told of, without an error. What dune has made since the last time is compared with
    what was made here: each such module's file with what came of it. From then on dune's counts, for all of them. *)

(** {1 Files, for the neighbours}
    What is written here can be a link to one of dune's, and somebody may be reading it: so a file is never written into, but replaced. *)

val make_folder : string -> unit
val remove : string -> unit
val write : string -> string -> unit
val link : string -> string -> unit
val stamp : string -> float * int
(** Another one when the file is another one. *)

val in_app : string -> string -> string option
(** [in_app home path]: the path in the app, when it is in there. *)
