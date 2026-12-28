(** Programs that [fennec] carries as texts, because they have to be made by the compiler of the project: what is compiled by one version of OCaml is of no use to another.

    What the texts come to is there already the next time, in a folder that is called by all that it is made of. One that nobody has called for a week is taken away. *)

type t

val begin_ : compiler:string -> folder:string -> ?of_:string -> into:string -> (string * string) list -> string list -> t
(** These files, by their names and texts, with these words between the compiler and them. A text in C is linked with them. [into] is the name of what is made, and [of_] says what else it depends on. It does not wait. *)

val state : t -> [ `Making | `Made of string | `Wrong of string ]
(** The file, or what the compiler has said. *)

val make : compiler:string -> folder:string -> ?of_:string -> into:string -> (string * string) list -> string list -> (string, string) result
(** The same, and waits. *)

val stop : t -> unit
(** Nobody needs it any more. *)
