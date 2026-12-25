(** DDP-over-WebSocket server wiring: bridges a {!Fennec_pulse.Reactive} instance to a
    {!Fennec_ddp.Session} and serves it over a live {!Paw.Ws_channel.t}. The bridge is
    delta-driven — publications feed the session's sink straight from [observe_changes] (no merge
    box, no polling) — and methods route through the reactive instance's [call], with a reactive
    [Error] mapped to the DDP error payload.

    Most apps reach this through the {!Fennec_pulse_app} facade ([serve_ddp]) rather than applying the
    functor by hand; the direct form is one [Make]-then-[paw]:

    {[ module Ddp = Fennec_pulse_server.Make (R)   (* R : Fennec_pulse.Reactive.REACTIVE *)

       (* the websocket paw, dropped into an endpoint's pipeline; seeds user id from native Accounts *)
       let ddp = Ddp.paw () ]} *)

(** [Make (R)] wires the reactive instance [R] to a DDP transport. *)
module Make (R : Fennec_pulse.Reactive.REACTIVE) : sig
  (** [serve ?user_id ?login_session ?remote_ip ?session_id ch] runs a DDP session on a raw [/websocket] channel:
      one DDP JSON message per text frame, decoded into the session and emitted back. Tears the
      session down on close. [session_id] defaults to a fresh ObjectId. [user_id] seeds the
      connection identity for tests/custom transports; the normal framework websocket paw derives it
      from native Accounts. [login_session] is the Accounts session that they are signed in with: when
      it has ended, the connection does not stay ({!Paw.Ws_channel.t}'s [may_stay]). [remote_ip] is the client's peer IP, used by the Accounts auth methods
      for rate limiting (the framework paw fills it from the [Conn]).

      A method or a publication that refuses ({!Pulse.Forbidden}, {!Pulse.Missing}, {!Pulse.Invalid})
      answers with that code and reason. One that fails with another exception tells the client no more
      than ["500"]; [log] gets the rest as an event like ["500 CALL dens.rename Not_found"], with
      ["SUB"] for a publication (default: a line on stderr; the framework paw uses the request log of
      its endpoint). A name that nobody registered is there as a ["404"]. *)
  val serve :
    ?user_id:string -> ?login_session:string -> ?remote_ip:string -> ?log:(Paw.Access.t -> unit) -> ?session_id:string -> Paw.Ws_channel.t -> unit

  (** [logged ?log ~kind name f] is [f ()], and a failure of it is told to [log] as {!serve} tells it,
      before it goes on to the caller. A refusal is no failure. *)
  val logged : ?log:(Paw.Access.t -> unit) -> kind:string -> string -> (unit -> 'a) -> 'a

  (** [serve_sockjs ?user_id ?remote_ip ?session_id ch] is {!serve} for a SockJS channel: it sends
      the open frame, then unwraps/wraps DDP messages in SockJS array frames (for the unmodified
      Meteor browser client). *)
  val serve_sockjs :
    ?user_id:string -> ?login_session:string -> ?remote_ip:string -> ?log:(Paw.Access.t -> unit) -> ?session_id:string -> Paw.Ws_channel.t -> unit

  (** [paw ?path ()] is the websocket paw serving DDP at [path] (default [/websocket]). It
      automatically seeds the DDP session user id (and the client IP for auth rate limiting) from the
      [Conn], and installs the built-in Accounts methods ([login], [logout], [currentUser], ...).
      [?user_id] is only for custom/test transports that intentionally override native Accounts. *)
  val paw : ?path:string -> ?origins:string list -> ?user_id:(Paw.Conn.t -> string option) -> unit -> Paw.t
end
