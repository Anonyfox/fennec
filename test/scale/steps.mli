(** What happens to an app at random, the same with the same seed: saves of every kind, of one file or of some, files that are deleted, moved and brought back. *)

type model = {
  areas : int;
  apps : int;
  first : (string, string) Hashtbl.t;  (** the files as they were *)
  current : (string, string) Hashtbl.t;
  random : Random.State.t;
  mutable number : int;
  mutable had : (string * string) list;  (** what some of them said before *)
}

val start : areas:int -> apps:int -> seed:int -> model

val next : model -> (string * string * string option) list
(** What it is called, the file, and what it says from now on. [None]: it is deleted. *)

val save : model -> string * string * string option
(** One save alone. *)

val keep : model -> string -> string option -> unit
(** That this has been done. *)

val changed : model -> string list
(** The files that are not as they were. *)

val is_beyond_dune : model -> dune:string list -> string -> bool
(** Dune compiles the program after all that it is linked with. While it finds something wrong in that, it says nothing of a [server.ml] that is another one than at first. *)

val wrong_files : string -> string list
(** Those that dune or the compiler finds an error in. A warning is none. *)
