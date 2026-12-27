(** Which modules each file of an app names, as [ocamldep] says it.

    Dune knows that as well. 3.23 leaves it in its folder for each file and 3.25 does not, so it is asked for here: once for each file as it is, by many files at a time, and what was said is
    there again at the next start. *)

type t

val create : string -> t
(** The file in which it is remembered. *)

val learn : t -> ocamldep:string -> folder:string -> string list -> unit
(** Of these files in the folder, given as the compiler gets them, those that are another one than before are asked about.
    @raise Failure with what [ocamldep] says when it cannot read one *)

val said : t -> string -> string list option
(** Of one that was learned about. *)

val in_line : string -> string list
(** What it says of one file. *)
