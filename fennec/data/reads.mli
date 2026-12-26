(** What a computation has read of the database, so that whoever keeps its answer hears when that may be another one.

    Who may see something is found out by reading: the role of a user, their membership of a team, a record of the app's own. Nobody has to say what such an
    answer rests on, for each read is noticed here, and the same queries can then be observed.

    {[
      let answer () = Accounts.permits uid Access.manage in
      let first, reads = Reads.ask answer in
      let ground = Reads.stand_on reads ~answer:first answer ~changed:wake_up in
      (* later, once [wake_up] was called *)
      if not (Reads.still ground) then start_again ()
    ]} *)

(** All that one computation has read. *)
type t

val none : t -> bool
(** It has read nothing, so its answer stays. *)

val ask : (unit -> 'a) -> 'a * t
(** Computes, and notices what is read meanwhile, by this fiber and those that it starts. *)

(** An answer, and what it rests on. *)
type ground

val stand_on : t -> answer:'a -> ?same:('a -> 'a -> bool) -> (unit -> 'a) -> changed:(unit -> unit) -> ground
(** [changed] is called when something of what was read is no longer as it was, from whichever fiber and domain has written it, so it should do no more than
    wake somebody up. What changed before anybody listened is not missed. *)

val still : ground -> bool
(** Asks again, and says whether the answer is the same. From then on what this has read counts.
    @raise exn whatever the computation raises; the answer from before stands then *)

val leave : ground -> unit
(** Nobody is told anything any more. *)

(**/**)

type key = Query of string * Burrow_core.Backend.query | Number of string * Bson.t * Bson.t option | All of string
type read = { key : key; begin_ : changed:(unit -> unit) -> unit -> unit }

val note : (unit -> read) -> unit
