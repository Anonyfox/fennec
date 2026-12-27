(** The modules of an app on one side, and who needs whom. A module that is changed can be compiled once those that it needs are, and
    has to be when one of them looks different from outside.

    Names are looked up as OCaml does it with what dune opens for a file: in the folder of a page first, then in those around it, then among
    the modules that all can name. *)

type t

type id = int

(** A module, by the library it is in and what its files are called there. *)
type about = {
  objects : string;  (** the folder of compiled modules: [.app.objs/byte] *)
  name : string;  (** [card], [pages__Shop__Index] *)
  within : string list;  (** the modules that stand for the folders it is in, from the outside in: [Pages], [Pages__Shop] *)
  is_folder : bool;  (** whether it is one of those itself. Then it is the last of [within] *)
  source : string;  (** [web/components/card.mlx] *)
  interface : string option;  (** its [.mli] *)
}

val create : unit -> t

val put : t -> about -> id
(** A module that is there from now on, or stands somewhere else now. Whoever has named it before it was there needs it from now on. *)

val remove : t -> id -> unit

val about : t -> id -> about
val is_there : t -> id -> bool

val find : t -> objects:string -> name:string -> id option
val of_file : t -> string -> id option
(** Whose source or interface this is. *)

val names_of : t -> id -> string list
val names : t -> id -> string list -> unit
(** What a module names, as [ocamldep -modules] says it, instead of what it did. *)

val path : string list -> string list
(** What the folders of [within] are called, each in the one around it: [Pages], [Shop]. *)

val needs : t -> id -> id list
(** The modules of the app that it names itself, and those of the folders it is in. *)

val meaning : t -> id -> string list -> id list
(** The same if these were the names that it says: those of its interface alone, say. *)

val needed_by : t -> id -> id list
(** Those that name it. *)

val below : t -> objects:string -> string -> id list
(** All that is in the folder of a library which the compiler calls so, however deep. *)

val all : t -> id list

val version : t -> int
(** Another number whenever a module came or went, or names others than before. *)
