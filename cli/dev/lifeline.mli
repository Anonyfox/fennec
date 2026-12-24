(** A program that ends in order even when the one that started it is killed.

    dune writes down what it has built when it ends, and only then. Files that a killed dune made are not in its record: once
    the sources are as the record knows them again (an undone edit, a branch switched back), the next dune takes those files
    for current and never makes them anew (3.23). What runs is then in no source.

    {[
      let watch = Lifeline.start ~mark:"_build/.watching" ~stdout ~stderr [ "dune"; "build"; "--watch" ] in
      …
      Unix.kill (Lifeline.pid watch) Sys.sigterm
    ]} *)

(** A program that was started so. *)
type t

(** Start a program in a session of its own, where a signal to this process's group does not reach it. It is asked to end when
    this process is gone, for whatever reason, and killed when it has not after {!patience}. The file [mark] is there as long as
    it runs, and stays when it was killed; its folder is made. *)
val start : mark:string -> stdout:Unix.file_descr -> stderr:Unix.file_descr -> string list -> t

(** The process between the two: it ends when the program has, with the same code, and passes SIGTERM on. *)
val pid : t -> int

(** Forget a process that has ended. *)
val close : t -> unit

(** Seconds that a program may take to end. *)
val patience : float

(** What [fennec __lifeline MARK PROGRAM …] does. *)
val hold : mark:string -> string list -> int

(** The name of that command. *)
val command : string
