(** How dune compiles a file, told by dune: [dune rules] names each command, and the files of one library differ in nothing but their names.
    So one file of each kind is asked for, and what comes out holds for its neighbours, those that dune has never seen included. *)

(** What dune says of the files that it was asked for. *)
type rule = {
  context : string;  (** [default] for the server, [browser] *)
  targets : string list;  (** by their paths in the context *)
  folder : string;  (** where it runs, by its path in the context, [""] for the context itself *)
  run : string list;  (** the program and its arguments *)
  libraries : string list;  (** those in C that it reads, [dlla_stubs.so]: by their paths in the context, or whole ones *)
}

val rules : root:string -> string -> rule list
(** What [dune rules] prints. [root] is the build folder, whose contexts the paths of targets begin with. Rules that run no program are left out.
    @raise Failure on what is no S-expression *)

val plain : string -> string
(** A path without what goes back: [a/../b] is [b]. *)

(** A part of a command, in which another file can take the place of the one that was asked for. *)
type word =
  | Word of string
  | Source of string  (** the source without its extension, and what follows: [Source ".mlx.pp.ml"] *)
  | Object of string  (** the module as its files are called, in their folder, and what follows: [Object ".cmo"] *)
  | Folders  (** where the folders stand that the compiler looks into *)
  | Opened  (** what is opened for the folder of a file, in a library that keeps its names to itself *)

type t = {
  pre : word list option;  (** makes an [.ml] of another language and prints it: [fur mlx] *)
  ppx : word list option;
  compile : word list;
  visible : string list;  (** those folders, in their order: a path in the context, or a whole one *)
  hidden : string list;
}

val questions : source:string -> objects:string -> name:string -> string list
(** The targets to ask for: what the compiler makes of a source, and what it is made from. [objects] is the folder of the library's modules
    ([.app.objs/byte]), [name] what this one is called there. *)

val derive : rule list -> context:string -> source:string -> objects:string -> name:string -> t option
(** [None] when dune does not know the file. *)

val fill : word list -> source:string -> objects:string -> name:string -> opened:string list -> folders:string list -> string list
(** The command for another file. [folders] are the arguments that take the place of {!Folders}. *)

val made : string -> string option
(** The [.ml] that is made of a source in another language: [a.mlx.ml] of [a.mlx]. *)

val prepared : string -> string
(** What the compiler is given: [a.mlx.pp.ml], [a.pp.mli]. What dune writes itself, [pages.ml-gen], is given as it is. *)

(** What a program is put together from, in this order, as dune would link it. *)
type linked = {
  program : string;  (** that links *)
  archives : string list;  (** [.cma] files: paths in the context, or whole ones *)
  modules : string list;
  stubs : string list;  (** the folders of the libraries in C that they need *)
}

val linked : rule list -> context:string -> target:string -> linked option
