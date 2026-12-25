(** Which ports are free for this run, so that several [fennec test] at a time, of one app or of many, keep out of each other's way. *)

(** Whether the block that begins with this port is ours until this process ends: no other [fennec test] has it, and no program but a
    leftover of [exe] answers there. *)
val block : exe:string -> int -> bool

(** Run what needs the ports of [fennec dev], which are the same for all, while no other [fennec test] does. *)
val alone : waiting:(unit -> unit) -> (unit -> 'a) -> 'a
