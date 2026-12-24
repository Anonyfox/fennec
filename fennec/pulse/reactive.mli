(** The reactive Meteor-style surface as a functor over a storage {!Fennec_mongo_backend.S} — one surface,
    instantiated on the in-memory engine ({!Mini}, pure → also JS) and, later, a native driver. The
    abstract collection type lets a single suite prove feature parity across backends.

    Reactivity is callback-driven (the backend's [observe_changes]); there is no Tracker here — a
    client supplies its own reactive graph (e.g. Fur signals) on top of the live deltas.

    Most apps reach this surface through the {!Fennec_pulse_app} facade rather than instantiating it
    by hand; the raw functor looks like:

    {[ module R = Fennec_pulse.Reactive.Make (Fennec_mongo_backend.Mini)

       let tasks = R.Collection.create ~name:"tasks" (Minimongo.create ())
       let () = R.publish "tasks" (fun _pub -> R.Cursor (R.cursor tasks ()))
       let () = R.methods [ "addTask", (fun _inv args -> ignore (R.Collection.insert tasks (List.hd args)); Bson.Null) ] ]} *)

(** A document — a BSON value (in practice a [Document]). *)
type doc = Bson.t

(** A live-observation handle; call [stop] to detach. *)
type live_handle = { stop : unit -> unit }

(** One field-level change emitted by a publication's live query — the fennec-internal {e Beat} of
    the Pulse. A DDP session lowers each beat onto the wire ([Fennec_ddp.Message]). This is distinct
    from the Meteor-compatible {!Collection.observe_changes} callbacks, which stay
    [added]/[changed]/[removed]; a beat is the same change reified as a value. *)
type beat =
  | Added of { collection : string; id : string; fields : (string * doc) list }
  | Changed of {
      collection : string;
      id : string;
      fields : (string * doc) list;
      cleared : string list;
    }
  | Removed of { collection : string; id : string }

(** The full reactive surface produced by {!Make}. *)
module type REACTIVE = sig
  (** The backend collection type this instance is built on. *)
  type backend_collection

  (** Raised by methods and by denied client writes: a [code] and a [reason] message. *)
  exception Error of { code : string; reason : string }

  (** The context a method runs in: the calling user (if any), the client's peer IP ([remote_ip],
      when the transport knows it — the Accounts auth methods rate-limit on it), whether this is a
      client-side latency-compensation simulation, and [set_user_id] — which rebinds the CONNECTION's
      user for all subsequent calls (the job of a login method; Meteor's [this.setUserId]).
      [login_session] is the Accounts session that the caller is signed in with. When it ends, the
      connection is closed; [set_user_id] without one is for as long as the connection is open.
      Off-connection (direct {!call}/{!apply}, simulations) [remote_ip] is [None] and [set_user_id] is
      a no-op.

      Methods are {b the} client write path — there is no allow/deny rule machinery in fennec, by
      decree: every client-originated data change is a method you wrote on the server. *)
  type invocation = {
    user_id : string option;
    remote_ip : string option;
    is_simulation : bool;
    login_session : string option;
    set_user_id : ?login_session:string -> string option -> unit;
  }

  (** A server method: [invocation -> args -> result]. *)
  type method_handler = invocation -> doc list -> doc

  (** Register named methods (RPC handlers). *)
  val methods : (string * method_handler) list -> unit

  (** [call ?user_id name args] invokes a registered method, returning its result (or raising
      {!Error} if absent). *)
  val call : ?user_id:string option -> string -> doc list -> doc

  (** [apply ?user_id ?remote_ip ?is_simulation ?login_session ?set_user_id name args] is [call] with explicit
      invocation context. *)
  val apply :
    ?user_id:string option ->
    ?remote_ip:string option ->
    ?is_simulation:bool ->
    ?login_session:string option ->
    ?set_user_id:(?login_session:string -> string option -> unit) ->
    string ->
    doc list ->
    doc

  (** [handle m f] attaches the server handler to a shared typed method value
      ({!Method.t}, declared once in code both sides link). The codec is the
      validation: a parameter-decode failure becomes a ["400"] {!Error} before [f] runs, and the
      result encodes on the way out. The typed twin of {!methods}. *)
  val handle : ('a, 'r) Method.t -> (invocation -> 'a -> 'r) -> unit

  (** Internal server-glue seam (installed once by [fennec.pulse.server]): a per-call lookup from
      collection name to the method's seeded id stream, so a handler's inserts mint the SAME ids the
      client's optimistic stub minted (latency compensation). Apps never call this. *)
  val set_seeded_id_provider : (string -> (int -> int) option) -> unit

  (** How a collection mints [_id]s: 17-char strings ([STRING]) or 24-hex ObjectIds ([MONGO]). *)
  type id_generation = STRING | MONGO

  (** MongoDB ObjectIds (24-char hex). *)
  module ObjectID : sig
    (** An ObjectId, as its hex string. *)
    type t = string

    (** [make ?hex ()] validates and returns [hex], or mints a fresh ObjectId. *)
    val make : ?hex:string -> unit -> t

    (** Whether a string is a valid 24-hex ObjectId. *)
    val is_valid : string -> bool

    (** The hex string of an ObjectId. *)
    val to_hex_string : t -> string

    (** ObjectId equality. *)
    val equals : t -> t -> bool
  end

  (** A reactive collection over the backend. *)
  module Collection : sig
    (** A collection handle. *)
    type t

    (** A lazy query over a collection. *)
    type cursor

    (** [create ?id_generation ?transform ?name backend] wraps a backend collection. [transform] is
        applied to user-visible documents (not to stored ones). [name] registers the collection for
        cross-collection [$lookup] and is its identity on the DDP wire; omitted (or [""]), the handle
        gets a UNIQUE synthetic ["_anon…"] name — never registered, never colliding with another
        anonymous handle in a client's cache (["_anon"]-prefixed names are reserved for this). *)
    val create :
      ?id_generation:id_generation ->
      ?transform:(doc -> doc) ->
      ?name:string ->
      backend_collection ->
      t

    (** The collection's name (the given one, or its synthetic ["_anon…"] identity). *)
    val name : t -> string

    (** [forget name] drops a named collection from this instance's [$lookup] registry — reclaim it
        for a dynamically-named (e.g. per-tenant) collection so it isn't pinned for the process
        lifetime. A no-op for an unregistered name. *)
    val forget : string -> unit

    (** [insert c d] inserts [d] (minting an [_id] per [id_generation] if absent) and returns it. *)
    val insert : t -> doc -> string

    (** Index ops on the underlying backend (the typed layer reconciles declared indexes at boot). *)
    val ensure_index : t -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit

    val drop_index : t -> name:string -> unit
    val index_names : t -> string list

    (** Install (or clear) the [{$jsonSchema: …}] structural validator on the backend (the typed
        layer installs the model's at boot, next to index reconcile). *)
    val ensure_validator : t -> Bson.t option -> unit

    (** A cursor's transform disposition: [Inherit] the collection's transform (the default),
        [Disable] it for this cursor, or [Override f] with a per-cursor transform. (Replaces the old
        [(doc -> doc) option option] triple-state.) *)
    type cursor_transform = Inherit | Disable | Override of (doc -> doc)

    (** [find c ?selector ?sort ?skip ?limit ?fields ?transform ()] builds a cursor. It has at most
        [limit] documents, so none for zero and below, and all of them without a [limit]. A negative
        [skip] skips nothing. [transform] defaults to [Inherit]; pass [Disable] to turn the transform
        off for this cursor, or [Override f] to set a per-cursor one. *)
    val find :
      t ->
      ?selector:doc ->
      ?sort:doc ->
      ?skip:int ->
      ?limit:int ->
      ?fields:doc ->
      ?transform:cursor_transform ->
      unit ->
      cursor

    (** The cursor's documents (windowed + projected, with the transform applied). *)
    val fetch : cursor -> doc list

    (** [map cur f] maps over the cursor's documents. *)
    val map : cursor -> (doc -> 'a) -> 'a list

    (** [for_each cur f] iterates the cursor's documents. *)
    val for_each : cursor -> (doc -> unit) -> unit

    (** The first document matching the selector (after sort), or [None]. *)
    val find_one : t -> ?selector:doc -> ?sort:doc -> ?fields:doc -> unit -> doc option

    (** The number of documents matching the selector (ignores skip/limit). *)
    val count : t -> ?selector:doc -> unit -> int

    (** [aggregate c pipeline] runs the aggregation pipeline (a list of stage documents) and returns
        the result documents. One-shot, not a reactive cursor; rows are computed, so the collection
        transform is NOT applied. *)
    val aggregate : t -> doc list -> doc list

    (** [distinct c ~key ?selector ()] — the distinct values of [key] across documents matching
        [selector] (array values unwrapped, deduped). Untransformed. *)
    val distinct : t -> key:string -> ?selector:doc -> unit -> doc list

    (** [update c ?multi ?upsert selector modifier] — the number affected. *)
    val update : t -> ?multi:bool -> ?upsert:bool -> doc -> doc -> int

    (** The result of an {!upsert}: documents affected, and the inserted [_id] if it inserted. *)
    type upsert_result = { number_affected : int; inserted_id : string option }

    (** [upsert c ?multi selector modifier] updates or inserts, reporting whether it inserted (it
        detects a true insert by snapshotting, since a Mongo upsert-insert reports nModified=0). *)
    val upsert : t -> ?multi:bool -> doc -> doc -> upsert_result

    (** [remove c selector] — the number removed. *)
    val remove : t -> doc -> int

    (** Field-level live observation over a cursor: [added id fields], [changed id fields cleared],
        [removed id]. *)
    val observe_changes :
      cursor ->
      ?added:(string -> doc -> unit) ->
      ?changed:(string -> doc -> string list -> unit) ->
      ?removed:(string -> unit) ->
      unit ->
      live_handle

    (** Document-level ordered observation: re-fetches the sorted window and diffs, so sort/skip/
        limit are honored and callbacks receive whole documents — the full Meteor callback family:
        [added]/[added_at doc index before], [changed]/[changed_at new old index],
        [removed]/[removed_at doc index], and [moved_to doc from_index to_index before]. This is the
        in-process ordered API; the DDP {e wire} stays unordered (exactly like Meteor's own server —
        per the DDP spec, the ordered messages "are not currently used by Meteor"; clients re-sort
        in minimongo, so publish the fields you sort by). *)
    val observe :
      cursor ->
      ?added:(doc -> unit) ->
      ?changed:(doc -> doc -> unit) ->
      ?removed:(doc -> unit) ->
      ?added_at:(doc -> int -> string option -> unit) ->
      ?changed_at:(doc -> doc -> int -> unit) ->
      ?removed_at:(doc -> int -> unit) ->
      ?moved_to:(doc -> int -> int -> string option -> unit) ->
      unit ->
      live_handle

  end

  (** What a publication returns: one cursor or several (a multi-collection publication). *)
  type cursor_kind = Cursor of Collection.cursor | Cursors of Collection.cursor list

  (** The context a publication runs in. [user_id] is the Accounts user bound to the live
      connection, or [None] for anonymous clients. [params] are the subscription arguments. *)
  type publication = {
    user_id : string option;
    params : doc list;
  }

  (** [cursor coll ?selector ?sort ?skip ?limit ?fields ()] is a convenience cursor builder for
      publications. *)
  val cursor :
    Collection.t ->
    ?selector:doc ->
    ?sort:doc ->
    ?skip:int ->
    ?limit:int ->
    ?fields:doc ->
    unit ->
    Collection.cursor

  (** [publish name f] registers a publication: [f pub] yields the cursor(s) to feed subscribers,
      where [pub.user_id] is the current Accounts identity and [pub.params] are the subscription
      arguments. Return a cursor whose selector uses those fields for user-scoped or parameterized
      live data. *)
  val publish : string -> (publication -> cursor_kind) -> unit

  (** A live subscription: read the merged documents (all, or per collection), the collection names,
      readiness, and a [stop]. *)
  type subscription = {
    documents : unit -> (string * doc) list;
    documents_of : string -> (string * doc) list;
    collections : unit -> string list;
    is_ready : unit -> bool;
    stop : unit -> unit;
  }

  (** [subscribe name] is a server-side {e snapshot / inspection} helper, NOT the live transport.
      It runs the named publication with EMPTY params into a per-collection merge box and returns a
      {!subscription} whose [documents]/[documents_of] are snapshot getters (current merged state) and
      whose [is_ready] is always [true]. It does not stream and cannot carry subscription arguments.
      For anything real — parameterized subscriptions, live per-document deltas, the DDP session —
      use {!run_publication} ([~params], delta-driven, multiplexer-shared); that is what a session
      feeds its sink from (DATAFLOW.md §5b). Reach for [subscribe] only to snapshot a no-arg
      publication in-process (e.g. a test or an admin inspector). *)
  val subscribe : string -> subscription

  (** The names of the registered publications (e.g. to wire a transport). *)
  val publications : unit -> string list

  (** The names of the registered methods. *)
  val method_names : unit -> string list

  (** [run_publication name ~user_id ~params ~on] runs the named publication's cursors, delivering
      each field-level observe delta to [on] as a {!beat}. This is the delta-driven entry a DDP
      session feeds its sink from; [user_id] is threaded from the native Accounts session. Each
      cursor is backed by a SHARED backend observe (the multiplexer): every subscription with the
      same (collection, query) rides one observe, yet [on] still receives the full initial state
      synchronously before this returns. An unknown publication yields a no-op handle. *)
  val run_publication :
    string -> user_id:string option -> params:doc list -> on:(beat -> unit) -> live_handle

  (** Number of active SHARED backend observes — the observe multiplexer collapses every subscription
      with the same (collection, query) onto one, so this counts distinct live queries, not
      subscriptions. An operational scalability gauge. *)
  val live_query_count : unit -> int

  (** [fence k] — the write fence: runs [k] once every delta already committed has been DELIVERED to
      the live subscribers, draining the two fan-out hops in order (backend change stream, then the
      multiplexer fans). The DDP session sends a method's [updated] through this, so the client's cue
      to drop its optimistic simulation can never overtake the method's own data deltas. Exact on the
      in-memory backend; best-effort over mongod (whose stream delivery is asynchronous — see the
      driver's fence note). Immediate when nothing is in flight. *)
  val fence : (unit -> unit) -> unit

  (** Pure EJSON structural operations. *)
  module EJSON : sig
    (** Value equality; [key_order_sensitive] (default false) controls document field-order. *)
    val equals : ?key_order_sensitive:bool -> doc -> doc -> bool

    (** A deep copy. *)
    val clone : doc -> doc
  end
end

(** Build the reactive surface over a storage backend. *)
module Make (B : Fennec_mongo_backend.S) : REACTIVE with type backend_collection = B.collection

(** The in-memory instance — pure, also compiles to JavaScript; the default for dev and test. *)
module Mini : REACTIVE with type backend_collection = Minimongo.t
