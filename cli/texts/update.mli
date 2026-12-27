(** [fennec texts]: what the code of an app says and [texts/] does not have yet. *)

val said : unit -> Said.t list
(** By the files of the app in this folder, tests and made-up data left out. *)

val run : string list -> (string, string) result
(** Brings each file of [texts/] up to date, and makes one for each of these languages that has none. What it has done, in words. *)

val lacking : Texts.t -> string list
(** For each language that lacks something, where the first of it is said and how many there are, as a compiler warns. *)
