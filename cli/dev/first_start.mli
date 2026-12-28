(** Whether an app is new here, as after a clone or [fennec clean]. *)

val is_due : Fennec_loop.Side.places -> files:string list -> bool
(** Dune has compiled less than half of the modules that these files of the project are. Then it is left with what the app stands on, and [fennec] compiles the app by itself, which takes it a fraction of
    the time; dune builds everything afterwards, when nobody waits. *)
