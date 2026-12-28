(** This very command from the beginning, with what is installed now. *)

val start : unit -> 'a
(** The process becomes that: its number, its terminal and whoever waits for it stay. The arguments, the environment and the folder are those that it was started with.
    What it has started itself has to be ended before ({!Ending.now}). *)
