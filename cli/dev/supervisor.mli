(** [fennec dev]: from a save to a server that has it, and what is told of that on the way.

    The parts are elsewhere: who has saved something ({!Fennec_watch.Watch}); the types, the tests, the pages and the next server ({!Fennec_live.Live}); dune, which builds the same once nobody
    waits, and has the last word ({!Dune_build}). Here is in what order they follow, and what of it a person ({!Ui}) and an agent ({!Verdict}) are told. *)

val run : ui:Ui.t -> ?port:int -> ?until_idle:bool -> ?console:Console_app.program -> App.t -> 'a
(** Never returns: {!Ending} is the way out, and has been told what to take back. Without a [port] it is the project's own
    ({!Home_port}). [until_idle]: it ends when nobody has needed it for an hour. [console]: with its prompt as the last line of the terminal. *)
