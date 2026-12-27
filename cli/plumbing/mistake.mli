(** What esbuild and the CSS compilers find wrong in a source, told as the OCaml compiler and dune tell it, so that the terminal
    of [fennec dev], an agent and an editor find the place.

    {[
      Mistake.explain "File \"../../web/main.css\", line 3, characters 9-10:\nError: Unexpected token Semicolon"
      = "File \"web/main.css\", line 3, characters 9-10:\n3 | .a { b: ; }\n             ^\nError: Unexpected token Semicolon"
    ]} *)

(** Name the file that the developer wrote, not the copy in dune's build folder that a rule reads, and show the line. [file] is
    the one that a place without a name is in, and [source] what it says, for whoever has it in memory. Text that names no place stays as it is. *)
val explain : ?file:string -> ?source:string -> string -> string

(** Whether it begins with a place. *)
val has_place : string -> bool
