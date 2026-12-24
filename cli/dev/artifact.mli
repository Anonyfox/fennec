(** A freshly built program: is it a complete, runnable image, and how is it started?

    A complete OCaml bytecode executable ends with the runtime magic ("Caml1999X…"); while dune
    is still writing the artifact during a rebuild, that trailer is not there yet. Checking it
    (a 12-byte read) lets the supervisor refuse to exec a half-written image — the actual cause
    of a "wrong magic number" crash under a rapid edit burst — without copying, waiting, or a
    temp file. *)

(** Does [path] currently end with the OCaml bytecode runtime magic? [false] if absent, too
    short, or unreadable. *)
val bytecode_ready : string -> bool

(** How to start [path]: bytecode through its interpreter, [ocamlrun server.bc], and not as the [#!] script that it is. Each
    build writes a new file, and macOS looks at a new program when it is started for the first time; the interpreter stays the
    same one. Anything else is started as it is.

    {[
      let program, argv = Artifact.command_of "_build/default/server.bc" in
      Unix.create_process program argv Unix.stdin Unix.stdout Unix.stderr
    ]} *)
val command_of : string -> string * string array
