(** What is left to do on one side until every module is compiled from what it says now: which can start, which have to wait for others, and
    which stay as they are because nothing that they need looks different.

    It does nothing by itself: whoever has it starts the jobs, in any number at once, and says how they ended. A module can change while a
    job for it runs; what comes out of that job then counts no more. *)

type t

type what =
  | Prepare  (** read the source: what it is once its extensions are gone, and which modules it names *)
  | Compile

type job = { id : Modules.id; what : what; turn : int  (** no other job has it *) }

val create : ?takes:(Modules.id -> float) -> ?share:int -> Modules.t -> t
(** All of them are compiled. [takes] is how long it is
    likely to be compiled, in any unit: of all that can start, the one that the longest work waits for is first. What is new is counted in
    with the rest once it is one in [share] of all that is not certain, or when nothing else can start. *)

val changed : t -> Modules.id -> unit
(** It says something new, or is new. *)

val gone : t -> Modules.id -> unit
(** Takes it out of the modules. Who needed it is compiled again, and says that it is missing or means another now. *)

val start : t -> job option
(** One that can start now, and counts as started. Those that need nothing which is not certain come first, and of these see {!create}. *)

val prepared : t -> job -> (string list, string) result -> unit
(** The names it says, or what is wrong with it. *)

val compiled : t -> job -> (Modules.id list, string) result -> unit
(** Those that have to be compiled again because of what came out, among those that go back to it, or what is wrong with it.

    They are compiled all at once, on trust that each of them will mean to the others what it did: nearly always all that has changed is that it was compiled with this one. Who was wrong to trust is
    named when the one that it was wrong about is done. *)

val once_more : t -> job -> unit
(** Nothing came out that would say anything: it was in the middle when something that it reads became another one. *)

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
