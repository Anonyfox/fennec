(** The programs that fennec runs while somebody looks on. Waiting for one is no deaf wait: fennec goes on drawing its
    line, answers Ctrl-C at once, and can end what it started.

    {[
      let asked = Command.run [ "dune"; "describe"; "--format"; "csexp" ] in
      if Command.succeeded asked then Csexp.parse asked.out else failwith asked.err
    ]} *)

(** How a program ended, and what it wrote. One that is not there ends with 127, as in a shell. *)
type ended = { status : Unix.process_status; out : string; err : string }

(** Whether it ended with 0. *)
val succeeded : ended -> bool

(** Programs that run one after the other, in the background. *)
type t

(** Start the first program; each other one starts when the one before it has ended, however it did. [env] is added to
    fennec's own environment. *)
val start : ?env:(string * string) list -> string list list -> t

(** Wait for all of them. *)
val wait : t -> ended list

(** Run one program to its end. *)
val run : ?env:(string * string) list -> string list -> ended

(** Fennec's own environment with these added or replaced. *)
val environment : (string * string) list -> string array

(** Wait for so many seconds; what runs in the background goes on. *)
val sleep : float -> unit

(** What to do about ten times a second in each of these waits. *)
val while_waiting : (unit -> unit) -> unit

(** End the programs that still run and wait until they are gone, for two seconds at most each. *)
val stop_all : unit -> unit
