(* Outbox — the transactional effects outbox: fire-and-forget effects (mail, webhooks — anything that ESCAPES the system).
   Enqueue is tx-aware (joins a workflow's transaction — a raised workflow sends nothing); a resident worker for each kind claims
   and delivers, and tries again what fails; the intent [_id] is the idempotency key, so exactly-once-effect =
   at-least-once-delivery + idempotent-handler. Full protocol in the .ml header. Userland never sees this — effect verbs
   ([Mail.send]) and the typed [Fennec.Pulse.Outbox] (an app's own effects) call {!enqueue}. *)

val coll_name : string
(** The internal collection ([_fennec_outbox]) — exposed for tests/diagnostics that inspect intents. *)

val register : kind:string -> ?at_once:int -> (id:string -> Bson.t -> unit) -> unit
(** Register the deliverer for an effect [kind], before {!start}. The handler receives the intent id (the external
    dedup key) and the payload; a raise is a delivery failure, which is told in the log and tried again with growing pauses for
    three days. One is delivered after the other, or [at_once] beside each other, for those that wait for another server. *)

val enqueue : kind:string -> payload:Bson.t -> unit
(** Owe an effect: atomic with the enclosing workflow's transaction (rolls back with it), a direct
    durable insert outside one. Never awaited. *)

val tick : clock:_ Eio.Time.clock -> Fennec_mongo_dynamic.Dynamic.collection -> unit
(** Delivers what is due now, and waits for that — so that tests drive delivery deterministically. *)

val start : sw:Eio.Switch.t -> clock:_ Eio.Time.clock -> unit
(** Fork the resident delivery workers at boot, one for each kind. *)

val reset : unit -> unit
(** Clear the handler registry (tests). *)
