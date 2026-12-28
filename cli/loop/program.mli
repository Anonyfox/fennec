(** What an app is as a program, without linking one: which archives come first and are the same for every run, and which modules of the app
    follow, for a server or for some tests. *)

(** As dune would link it. Archives are whole paths. *)
type t = {
  ocamlc : string;  (** the project's own compiler *)
  packages : string list;  (** the framework, and what comes from outside *)
  stubs : string list;  (** the folders of their libraries in C *)
  for_tests : string list;  (** what only a run of tests has beside them *)
  own : part list;  (** what the app consists of, in this order *)
}

and part =
  | Archive of string  (** made by dune, of its [private/] or [texts/] *)
  | Library of string  (** its modules, by the folder of what is compiled: [.app.objs/byte] *)

val library : string -> string * string
(** Its name and its folder, by the folder of what is compiled. *)

val targets : home:string -> string list
(** What dune has to be asked for. *)

val derive : Recipe.rule list -> dune:string -> home:string -> t
(** [dune] is its build folder.
    @raise Failure when the app has no server as Fennec makes one *)

val archives : t -> string list
(** All that have to be there before the app is compiled. The project can have a package in it, or be the one that has Fennec: then they are dune's to make. *)

val in_order : Modules.t -> says:(string -> string list) -> objects:string -> Modules.id list
(** The modules of a library, each after what it needs, and else as dune does it: what a module does when it is loaded happens in the same order.
    [says] is what a file names: a module and its interface seldom name the same. *)

val concerned : Modules.t -> Modules.id list -> Modules.id list
(** These, and all that use them, however far away. *)

val with_needs : Modules.t -> Modules.id list -> Modules.id list
(** These, and all that they use. *)

val has_tests : Modules.t -> Modules.id -> bool
