(** The reactive Meteor-style surface as a functor over a storage {!Burrow_core.Backend.S} — one surface,
    instantiated on the in-memory engine ({!Mini}, pure → also JS) and, later, a native driver. The
    abstract collection type lets a single suite prove feature parity across backends.

    Reactivity is callback-driven (the backend's [observe_changes]); there is no Tracker here — a
    client supplies its own reactive graph (e.g. Fur signals) on top of the live deltas.

    Most apps reach this surface through the {!Fennec_pulse_app} facade rather than instantiating it
    by hand; the raw functor looks like:

    {[ module R = Fennec_pulse.Reactive.Make (Burrow_core.Memory)

       let tasks = R.Collection.create ~name:"tasks" (Minimongo.create ())
       let () = R.publish "tasks" (fun _pub -> R.Cursor (R.cursor tasks ()))
       let () = R.methods [ "addTask", (fun _inv args -> ignore (R.Collection.insert tasks (List.hd args)); Bson.Null) ] ]} *)

(** A document — a BSON value (in practice a [Document]). *)
type doc = Bson.t

(** A live-observation handle; call [stop] to detach. *)
type live_handle = { stop : unit -> unit }

(** What the answer of a publication rests on: [still ()] asks again whether it is the same, and [leave] ends the watching. *)
type ground = { still : unit -> bool; leave : unit -> unit }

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
        applied to user-visible documents (not to stored ones). [name] is its identity on
        the DDP wire; omitted (or [""]), the handle gets a UNIQUE synthetic ["_anon…"] name, never colliding with another
        anonymous handle in a client's cache (["_anon"]-prefixed names are reserved for this). *)
    val create :
      ?id_generation:id_generation ->
      ?transform:(doc -> doc) ->
      ?name:string ->
      backend_collection ->
      t

    (** The collection's name (the given one, or its synthetic ["_anon…"] identity). *)
    val name : t -> string

    (** [insert c d] inserts [d] (minting an [_id] per [id_generation] if absent) and returns it. *)
    val insert : t -> doc -> string

    (** The same for many, in one write. *)
    val insert_many : t -> doc list -> string list

    (** Index ops on the underlying backend (the typed layer reconciles declared indexes at boot). *)
    val ensure_index : ?partial:Bson.t -> ?options:(string * Bson.t) list -> t -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit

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

    (** [upsert c ?multi selector modifier] updates or inserts, in one write, and says which. *)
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

    (** Document-level observation: sort/skip/limit are honored and callbacks receive whole
        documents — the full Meteor callback family: [added]/[added_at doc index before],
        [changed]/[changed_at new old index], [removed]/[removed_at doc index], and
        [moved_to doc from_index to_index before]. For who asks for places, by one of the last four, the
        window is fetched again and compared, once for all that a write or a transaction has changed; without
        them nothing is fetched again. This is the in-process ordered API; the DDP {e wire} stays unordered (exactly like
        Meteor's own server — per the DDP spec, the ordered messages "are not currently used by
        Meteor"; clients re-sort in minimongo, so publish the fields you sort by). *)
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
  type cursor_kind =
    | Cursor of Collection.cursor
    | Cursors of Collection.cursor list
    | With_total of string * Collection.cursor
        (** and how many match without the limit: a document of {!Publication.totals} with this [_id] *)

  (** The context a publication runs in. [user_id] is the Accounts user bound to the live
      connection, or [None] for anonymous clients. [params] are the subscription arguments. One that reads to find out
      what this user may see says so with [stands_on], before it raises if it refuses: what it gives there begins to watch, and calls what it gets when the
      answer may be another one. *)
  type publication = {
    user_id : string option;
    params : doc list;
    stands_on : (changed:(unit -> unit) -> ground) -> unit;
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
      live data. A cursor with an [Override] sends what that makes of each document, from the first one on and with
      each change. *)
  val publish : string -> (publication -> cursor_kind) -> unit

  (** The names of the registered publications (e.g. to wire a transport). *)
  val publications : unit -> string list

  (** The names of the registered methods. *)
  val method_names : unit -> string list

  (** Whether there is one with this name. *)
  val is_publication : string -> bool

  val is_method : string -> bool

  (** [run_publication name ~user_id ~params ~on] observes the cursors of a publication for one subscription. [on]
      hears of each document that is there, before this returns, and from then on of each change, as {!beat}s. This is what
      a DDP session does, with the [user_id] of its Accounts session. However many subscribe to the same query, the database
      works out once what a write means for it. An unknown publication sends nothing. [stands_on] hears what its answer rests on, if it says so. *)
  val run_publication :
    ?stands_on:((changed:(unit -> unit) -> ground) -> unit) ->
    string -> user_id:string option -> params:doc list -> on:(beat -> unit) -> live_handle

  (** [fence k] runs [k] once the subscriptions know of all that this program has written until now. A session sends a
      method's [updated] through it: at that the client drops what it has shown for the method in advance, so it must have
      what the method did by then. It runs at once if nothing is on its way. *)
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
module Make (B : Burrow_core.Backend.S) : REACTIVE with type backend_collection = B.collection

(** The in-memory instance — pure, also compiles to JavaScript; the default for dev and test. *)
module Mini : REACTIVE with type backend_collection = Minimongo.t
