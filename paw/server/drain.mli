(** Graceful shutdown for {!Server.run}: stop accepting, let the requests being answered finish, then
    close what is left — idle keep-alive connections and websockets, whose clients reconnect to the
    next process. Eio's own [run_server ~stop] waits for every connection, which a browser's idle
    keep-alive or websocket never ends.

    The per-request cost is one uncontended atomic increment and decrement (a padded counter per
    domain slot); the counts are summed only while shutting down. *)

type t

val create : unit -> t

(** A request was read and is being answered. *)
val enter : t -> unit

(** Its answer was written (or the connection became a websocket). *)
val leave : t -> unit

(** Requests being answered right now, across every domain. *)
val in_flight : t -> int

(** Shutdown has begun: a response answered now closes its connection. *)
val stopping : t -> bool

(** Resolved when shutdown begins — the listeners' [~stop]. *)
val stopped : t -> unit Eio.Promise.t

(** Begin the shutdown (idempotent). *)
val begin_stop : t -> unit

(** Block until no request is in flight, or [grace] seconds pass. *)
val quiet : t -> clock:_ Eio.Time.clock -> grace:float -> unit
