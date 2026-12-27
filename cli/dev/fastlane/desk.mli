(** What each agent has yet to hear. It asks when its tool has ended, and is answered as soon as all that it has saved is decided: with what came of it, or with nothing if
    nothing is built from it. Nobody waits for the saves of somebody else.

    A verdict's problems belong to the saves that caused them, and those to the sessions that made them. Each session hears of its own once and in full, and of others' that they are not its own.

    Nothing here waits or reads: the loop of [fennec dev] says what happens, and hands out the answers. ['a] is who has asked. *)

type 'a t

type request =
  | Began of { session : string; call : string; files : string list }  (** a tool is about to run. No files: it can write whatever it likes *)
  | Ended of { session : string; call : string; files : string list }
  | Leaves of { session : string }  (** the turn is over: is there something of its own that it has to put right? *)
  | Settled  (** is all told that was saved? *)

(** The session of a harness that tells none: all is its own. *)
val anonymous : string

val create : about:string -> 'a t
(** [about] is what each session is told once, with the first thing that it hears. *)

val saved : 'a t -> string list -> unit

(** A verdict on all that was saved since the last one. [reads] has the files that one depends on. Without [tests] none ran, and those that failed before still do. *)
val told : 'a t -> summary:string -> tests:bool -> reads:(string -> string list) -> Finding.t list -> unit

val ask : 'a t -> now:float -> request -> 'a -> unit

(** Whose answer is ready, and it. [is_deciding]: there will be another verdict. [errors] has the failed requests after the one of that number, and the number of the last. *)
val answers : 'a t -> is_deciding:bool -> errors:(int -> string * int) -> ('a * string) list

(** They have gone without an answer, so it is still to be told. *)
val forget : 'a t -> ('a -> bool) -> unit
