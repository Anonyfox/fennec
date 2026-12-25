(** How many files the process may have open at a time. Each connection is one, so this is how many clients a server can have.

    {[
      Open_files.allow_enough ();
      Eio_main.run (fun env -> …)
    ]} *)

(** How many it may have open now, by the system's soft limit. *)
val limit : unit -> int

(** Asks the system for as many as a server may need: for 65,536 if it is allowed fewer, as far as that is granted. Of more than a
    million it gives back what is above it. It has to come before the event loop begins, which makes a table for all of them. *)
val allow_enough : unit -> unit
