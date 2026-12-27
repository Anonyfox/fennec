(** What is left to do on one side until every module is compiled from what it says now: which can start, which have to wait for others, and
    which stay as they are because nothing that they need looks different.

    It does nothing by itself: whoever has it starts the jobs, in any number at once, and says how they ended. A module can change while a
    job for it runs; what comes out of that job then counts no more. *)

type t

type what =
  | Prepare  (** read the source: what it is once its extensions are gone, and which modules it names *)
  | Compile

type job = { id : Modules.id; what : what; turn : int  (** no other job has it *) }

val create : ?looks:(Modules.id -> string option) -> ?takes:(Modules.id -> float) -> Modules.t -> t
(** All of them are compiled. [looks] is what one looks like from outside (see {!compiled}), and is asked when it changes for the first time. [takes] is how long it is
    likely to be compiled, in any unit: of all that can start, the one that the longest work waits for is first. *)

val changed : t -> Modules.id -> unit
(** It says something new, or is new. *)

val gone : t -> Modules.id -> unit
(** Takes it out of the modules. Who needed it is compiled again, and says that it is missing or means another now. *)

val start : t -> job option
(** One that can start now, and counts as started. Those that need nothing which is not certain come first, and of these see {!create}. *)

val prepared : t -> job -> (string list, string) result -> unit
(** The names it says, or what is wrong with it. *)

(** What came out of a module that is right. *)
type outcome = {
  looks : string;  (** what it is from outside: its [.cmi], or a digest of that *)
  expected : (Modules.id * string) list;
      (** What others will look like once they are compiled again, if all that changes in them is that they were compiled with this one. They have to look like
          that already: who needs them is compiled with it, beside them. Whether it was right is seen when they are done. *)
}

val compiled : t -> job -> (outcome, string) result -> unit
(** What came out, or what is wrong with it. *)

val is_wanted : t -> job -> bool
(** Whether what comes out of it still counts. *)

val settle : t -> unit
(** Somebody else has compiled all of them. What runs counts no more. *)

val is_done : t -> bool
(** Nothing can start any more, and nothing runs. *)

val wrong : t -> (Modules.id * string) list
(** What is wrong, by module. Those that need one of these are not looked at, as in dune. *)

val stuck : t -> Modules.id list
(** Modules that wait for each other, once all is done. *)
