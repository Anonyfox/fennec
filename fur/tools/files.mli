val read : string -> string
val write : string -> string -> unit

(** Every [.mlx] below a folder, by its place in it, in order. Of a folder that is not there none. *)
val mlx : string -> string list
