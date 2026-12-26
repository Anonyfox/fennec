(** [fennec new NAME]: an app that builds, serves, lives on in the browser and has a test. *)

(** Its files, each with its path in the project. *)
val files : name:string -> (string * string) list

(** Writes them into a folder of that name.
    @param in_dir where the folder is made (default: here)
    @return the exit code: 1 for a name that is none, or a folder with something in it *)
val run : ?in_dir:string -> string -> int
