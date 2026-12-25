(** The components that say [let island = Island.v __FILE__ json make]. *)

(** Their modules, of the components in this folder. *)
val of_components : string -> string list

(** The program that wakes them on a page. *)
val boot : string list -> string
