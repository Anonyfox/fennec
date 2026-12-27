(** How a freshly built program is started. *)

(** How to start [path]: bytecode through its interpreter, [ocamlrun server.bc], and not as the [#!] script that it is. Each
    build writes a new file, and macOS looks at a new program when it is started for the first time; the interpreter stays the
    same one. Anything else is started as it is.

    {[
      let program, argv = Artifact.command_of "_build/default/server.bc" in
      Unix.create_process program argv Unix.stdin Unix.stdout Unix.stderr
    ]} *)
val command_of : string -> string * string array
