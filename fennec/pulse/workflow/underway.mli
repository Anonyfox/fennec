(** What a server does beside its answers, jobs, mails that are being sent, and how that comes to an end with it. *)

val during : (unit -> 'a) -> 'a
(** The server waits for this when it ends, as long as it can. *)

val is_ending : unit -> bool
(** Nothing new is begun any more. *)

val until_the_end : (unit -> unit) -> unit
(** For what has no end of its own: it is cancelled when the server begins to end. *)

val begin_to_end : unit -> unit

val finish : clock:_ Eio.Time.clock -> within:float -> unit
(** Waits until nothing is underway, but not longer than so many seconds. *)

val reset : unit -> unit
(** The next server of this process (tests). *)
