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

(** Run one program to its end. [unless] is asked about ten times a second whether nobody wants it any more: then it is ended before its
    time, asked to at first and killed a second later. *)
val run : ?env:(string * string) list -> ?unless:(unit -> bool) -> string list -> ended

(** What [unless] is where nothing else is said: it is wanted to its end. *)
val never : unit -> bool

(** Wait until there is something to read, be it the end. [false] if [unless], asked as often, came first. *)
val readable : ?unless:(unit -> bool) -> Unix.file_descr -> bool

(** Fennec's own environment with these added or replaced. *)
val environment : (string * string) list -> string array

(** Wait for so many seconds; what runs in the background goes on. *)
val sleep : float -> unit

(** What to do about ten times a second in each of these waits. *)
val while_waiting : (unit -> unit) -> unit

(** End the programs that still run and wait until they are gone, for two seconds at most each. *)
val stop_all : unit -> unit
