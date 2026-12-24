(** The dev ports, held by the supervisor across server restarts: each port is bound ONCE and the
    same listening socket is handed to every server spawned ([FENNEC_LISTEN_FDS]), so a connection
    made while the old server stops and the new one boots waits in the backlog instead of being
    refused. The sockets are close-on-exec except during the server's own spawn ({!inheritable}). *)

(** The ports that this process holds. *)
type t

(** None yet, of those at the addresses where the server listens. *)
val create : Paw.Listener.t -> t

(** Hold exactly [ports]: bind any not held yet (best effort — a port someone else holds is left to
    the server, which reports the conflict), keep the ones already held, close the rest. The bind
    uses SO_REUSEPORT, so it can join a port the first dev server still listens on (Paw opts its own
    dev sockets in after their bind) — called BEFORE that server stops, new connections queue for the
    next one. *)
val hold : t -> int list -> unit

(** The ports currently held. *)
val ports : t -> int list

(** The [FENNEC_LISTEN_FDS] value for the held sockets. *)
val env_value : t -> string

(** Run [f] (the server's spawn) with the held sockets inheritable; close-on-exec again after. *)
val inheritable : t -> (unit -> 'a) -> 'a

(** Close every held socket. *)
val release_all : t -> unit

(** The port of a dev URL the server reported ([http://localhost:9134] → [9134]). *)
val port_of_url : string -> int option
