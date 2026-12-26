(** [fennec test new <cut> <name>]: the first file of a suite. *)

(** Which there are: ["http"], ["browser"], ["system"]. *)
val cuts : string list

(** Writes [test/<cut>/<name>_test.ml] in the app's folder, and says so. An [Error] for an unknown cut, a name that is none, or a file that
    is there already. *)
val create : app:string -> cut:string -> name:string -> (string, string) result
