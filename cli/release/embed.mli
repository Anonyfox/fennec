(** The files that an app serves, as a module of OCaml: in a release they are part of the program. *)

(** [source files] is the text of it, [files] being the name and the bytes of each. It has [lookup : string -> string option] and
    [paths : string list]. *)
val source : (string * string) list -> string

(** Whether [text] is such a module. While an app is developed there is another in its place, which has no file. *)
val is_source : string -> bool
