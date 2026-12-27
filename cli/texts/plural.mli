(** Which form of a word a number wants, as the head of a file of translations says it:
    [nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 ? 1 : 2);] *)

type t

(** Two forms, the first for one: as in English and German, and where nothing is said. *)
val one_or_many : t

val parse : string -> (t, string) result
val forms : t -> int
val form : t -> int -> int

(** The function in either language, from the number to the form. *)
val to_ocaml : t -> string

val to_js : t -> string
