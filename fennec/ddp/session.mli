(** The server-side DDP session — transport-agnostic. It consumes decoded {!Message.t} values and
    produces them via [emit]; a websocket shell just pipes the bytes. Extended (sub-tagged) mode:
    the server is stateless per session — each subscription's observe deltas are forwarded tagged
    with the sub id and the client merges (DATAFLOW.md §5b). Publications and methods are
    caller-supplied closures, so this is pure and unit-testable with no socket.

    {[
      (* wire a session to a transport: [emit] sends, [dispatch] consumes inbound messages *)
      let session =
        Session.create ~session_id:"S1"
          ~emit:(fun m -> ch.send (Message.encode m))
          ~publication:(Hashtbl.find_opt publications) ~method_:(Hashtbl.find_opt methods) ()
      in
      Session.dispatch session (Message.Connect { session = None; version = "1"; support = [] });
      Session.close session
    ]} *)

(** Where a running publication streams its live deltas; [collection] is per-doc, so one publication
    can feed several collections. The session wires these to tagged [added]/[changed]/[removed]/
    [ready] messages. *)
type sink = {
  added : collection:string -> id:string -> fields:(string * Bson.t) list -> unit;
  changed :
    collection:string -> id:string -> fields:(string * Bson.t) list -> cleared:string list -> unit;
  removed : collection:string -> id:string -> unit;
  ready : unit -> unit;
}

(** A handle to a running publication; [stop] tears it down. *)
type handle = { stop : unit -> unit }

(** What the answer of a publication rests on: [still ()] asks again whether it is the same, and [leave] ends the watching. *)
type ground = { still : unit -> bool; leave : unit -> unit }

(** The per-subscription context a publication runs in. [user_id] is the connection's current
    Accounts user (None = anonymous), and [params] are the client's subscription arguments. A publication that finds out by reading what this
    user may see says so with [stands_on], before it raises if it refuses: the function that it gives begins to watch, and calls what it gets, from any
    domain, when the answer may be another one. See {!look_again}. *)
type publication_ctx = {
  user_id : string option;
  params : Bson.t list;
  stands_on : (changed:(unit -> unit) -> ground) -> unit;
}

(** A publication: given a {!publication_ctx} and a {!sink}, start streaming and return a handle. *)
type publication = publication_ctx -> sink -> handle

(** The per-call context a method runs in: [user_id] is the connection's current user (None =
    anonymous), [remote_ip] is the client's peer IP when the transport knows it (used by the
    Accounts auth methods for brute-force rate limiting), [login_session] is the Accounts session that
    the user is signed in with, [set_user_id ?login_session] rebinds the user for the rest
    of the connection (a login method's job — the Meteor [this.setUserId]), and [random_seed] is the
    client's seed for deterministic id minting (latency compensation). *)
type method_ctx = {
  user_id : string option;
  remote_ip : string option;
  login_session : string option;
  set_user_id : ?login_session:string -> string option -> unit;
  random_seed : Bson.t option;
}

(** A server method: a per-call {!method_ctx} and arguments to a result value. *)
type method_fn = method_ctx -> Bson.t list -> Bson.t

(** A {!method_fn} or a {!publication} raises this for an application-level error (code + reason); the session maps it
    to the DDP error payload. Control exceptions ([Stack_overflow]/[Out_of_memory]) propagate; any
    other exception becomes a generic ["500"]. *)
exception Method_error of { code : string; reason : string }

(** Delta resync (v2, [Sub.have]): wraps a sink so the initial replay skips [added]s whose fields
    hash to what the client declared it holds, and [ready] emits explicit [removed] for held docs
    the replay did not cover (replacing the client's quiescence pass for that resubscription).
    Inert after [ready]. Applied automatically by {!dispatch}; exposed for tests. *)
val resync_wrap : have:(string * (string * string) list) list -> sink -> sink

(** A live session. *)
type t

(** [create ?user_id ?login_session ?remote_ip ?fence ?publication ?method_ ~session_id ~emit ()] builds a session: [emit]
    sends a message to the peer; [publication] and [method_] find what a [sub] or a [method] is about by its name, when it comes: without them there is none. [user_id] seeds the connection's authenticated user from an HTTP/browser
    handshake cookie before any method runs, and [login_session] says with which session. [remote_ip] is the client's peer IP, carried into every
    [method_ctx] for the auth methods' rate limiting. [fence k] must run [k] only once the data
    deltas of already-committed writes have been DELIVERED to this session — the write fence that
    keeps [updated] from overtaking a method's own writes (default: immediate, for tests and
    fenceless transports). [unknown] hears the names that are asked for and that nobody registered. [wake] is called, from any
    domain, when {!look_again} has something to do. *)
val create :
  ?user_id:string ->
  ?login_session:string ->
  ?remote_ip:string ->
  ?fence:((unit -> unit) -> unit) ->
  ?unknown:([ `Sub | `Method ] -> string -> unit) ->
  ?wake:(unit -> unit) ->
  ?publication:(string -> publication option) ->
  ?method_:(string -> method_fn option) ->
  session_id:string ->
  emit:(Message.t -> unit) ->
  unit ->
  t

(** The connection's current authenticated user (None = anonymous). *)
val user_id : t -> string option

(** The Accounts session that this user is signed in with. The connection is theirs for as long as that session lives; without one it is
    for good. *)
val login_session : t -> string option

(** [dispatch t m] advances the session on an incoming message: [connect]→[connected], [sub]→ run
    the publication (sub-tagged deltas) + [ready] or [nosub], [unsub]→stop + [nosub],
    [method]→[result] + [updated], [ping]→[pong]. *)
val dispatch : t -> Message.t -> unit

(** Asks those publications again whose answer may be another one by now, because somebody has another role, say. Those that are the same go on
    undisturbed. The others are stopped here and now, and the client is told to subscribe {!Message.Again}, which brings it what is new and takes away what it
    may not see any more. A subscription that was refused is asked for again in the same way once it would not be.

    [false] if the client does not understand that: then its connection has to end, and it begins anew with the next. It is to be called where {!dispatch}
    is, in the domain of the connection. *)
val look_again : t -> bool

(** [close t] stops all running subscriptions (the connection closed). *)
val close : t -> unit
