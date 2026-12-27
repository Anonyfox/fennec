(** Every [t "…"] of a file, found without compiling it, so that it is known in a moment what of an app nobody has translated. *)

type t = { text : string; many : string option; context : string option; file : string; line : int }

val in_text : file:string -> string -> t list
(** What only tests say is no text of the app. *)

val sources : string list -> (string * string) list
(** The files with OCaml or markup below these folders, and these files, with what is in them. *)

val key : t -> string
