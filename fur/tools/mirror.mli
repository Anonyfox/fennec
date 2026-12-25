(** The files of a folder, compiled once more for the browser. dune compiles no folder twice, so the second library has copies of
    them. *)

(** Writes the [dune.inc] that makes the copies, for a [dynamic_include]: all [.mlx] below [folder], beside each other. [path] is
    where the folder is in the project. *)
val write : folder:string -> path:string -> into:string -> unit
