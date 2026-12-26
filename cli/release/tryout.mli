(** The program is started once before anybody gets it: [server check] asks it for all of its pages, on nothing but an empty database in memory. *)

(** What it says of itself, or why it is none to hand out. Nothing of this machine's environment is in reach of it, so what it lacks is told. *)
val run : exe:string -> (string, string) result
