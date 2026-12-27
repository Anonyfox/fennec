(** Some tests of an app, run in a fork. *)

type runner

val runner : ocamlc:string -> folder:string -> packages:string list -> (runner option, string) result
(** What starts hunt, compiled against the hunt among these archives, once for each. [None]: the app is built without. *)

type t

val start : Forks.t -> runner -> folder:string -> files:string list -> only:string list -> libraries:(string * string) list -> t
(** The tests that stand in these sources, or with no source all, of these libraries, each by its name and the folder where its tests run. [files] are what they need after
    the packages. *)

type result = {
  passed : int;
  failed : int;
  said : string;  (** in hunt's words *)
  does_not_fit : bool;  (** the files could not be loaded: nothing is known of the tests *)
}

val result : t -> result option
(** Once it has ended. *)

val stop : t -> unit
(** Nobody wants it any more. *)
