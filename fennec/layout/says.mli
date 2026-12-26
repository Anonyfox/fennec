(** What a file says at the beginning of a line, for whoever has to know it before the file is compiled. The ppx compares it with the tree
    of the file ({!Facts.agree}), so a guess that is wrong is an error and never a surprise. *)

(** Whether it has [let name]. *)
val has : string -> name:string -> bool

(** Whether it has a [type t]. *)
val defines_t : string -> bool

(** The text of [let name = "…"]. *)
val text : string -> name:string -> string option
