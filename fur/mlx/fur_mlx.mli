(** The syntax of a [.mlx]: OCaml, with elements in it. {!Surface} says how it is written. *)

module Surface = Surface
module Positions = Positions

(** The tree of a file, for the compiler that runs this. Each place in it and in an error is that of the source. *)
val parse : file:string -> string -> (Parsetree.structure, Location.error) result

(** Tells a tree of {!Surface.read}'s text of the places in the source. *)
val in_source : Positions.t -> Ast_mapper.mapper

(** What dune asks of the preprocessor of a dialect: the tree of the file at this path, on stdout, as the compiler reads it. A
    mistake is told on stderr as the compiler does it. Gives the exit code. *)
val preprocess : string -> int
