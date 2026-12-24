(* The reactive Meteor surface as a functor over a storage backend — the ONE surface, instantiated
   on the in-memory minimongo engine ([Mini], pure → also JS) and (later) on a native driver. An
   explicit [REACTIVE] signature (with the collection type abstract) lets one test suite run against
   any backend and prove feature parity.

   Folds in the backend-agnostic features: idGeneration, document transform, cursor options
   (sort/skip/limit/fields), ObjectID, ordered observe, multi-collection publications, methods, and
   EJSON structural ops. Reactivity is callback-driven (the backend's observe_changes); there is no
   Tracker here — the client supplies its own reactive graph (e.g. Fur signals). *)

type doc = Bson.t
type live_handle = { stop : unit -> unit }

(* One field-level change a publication's live query emits — the fennec-internal "Beat" of the Pulse.
   A DDP session lowers each beat onto the wire (Fennec_ddp.Message). Distinct from the
   Meteor-compatible Collection.observe_changes callbacks, which stay added/changed/removed. *)
type beat =
  | Added of { collection : string; id : string; fields : (string * doc) list }
  | Changed of {
      collection : string;
      id : string;
      fields : (string * doc) list;
      cleared : string list;
    }
  | Removed of { collection : string; id : string }

module type REACTIVE = sig
  type backend_collection

  exception Error of { code : string; reason : string }

  type invocation = {
    user_id : string option;
    remote_ip : string option;
    is_simulation : bool;
    login_session : string option;
    set_user_id : ?login_session:string -> string option -> unit;
  }

  type method_handler = invocation -> doc list -> doc

  val methods : (string * method_handler) list -> unit
  val call : ?user_id:string option -> string -> doc list -> doc

  val apply :
    ?user_id:string option ->
    ?remote_ip:string option ->
    ?is_simulation:bool ->
    ?login_session:string option ->
    ?set_user_id:(?login_session:string -> string option -> unit) ->
    string ->
    doc list ->
    doc

  val handle : ('a, 'r) Method.t -> (invocation -> 'a -> 'r) -> unit
  val set_seeded_id_provider : (string -> (int -> int) option) -> unit

  type id_generation = STRING | MONGO

  module ObjectID : sig
    type t = string

    val make : ?hex:string -> unit -> t
    val is_valid : string -> bool
    val to_hex_string : t -> string
    val equals : t -> t -> bool
  end

  module Collection : sig
    type t
    type cursor

    (** a cursor's transform disposition: [Inherit] the collection's, [Disable] it, or [Override f] *)
    type cursor_transform = Inherit | Disable | Override of (doc -> doc)

    val create :
      ?id_generation:id_generation ->
      ?transform:(doc -> doc) ->
      ?name:string ->
      backend_collection ->
      t

    val name : t -> string
    val insert : t -> doc -> string
    val insert_many : t -> doc list -> string list

    (** Index ops on the underlying backend (the typed layer reconciles declared indexes at boot). *)
    val ensure_index : ?partial:Bson.t -> ?options:(string * Bson.t) list -> t -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit

    val drop_index : t -> name:string -> unit
    val index_names : t -> string list
    val ensure_validator : t -> Bson.t option -> unit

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

    val fetch : cursor -> doc list
    val map : cursor -> (doc -> 'a) -> 'a list
    val for_each : cursor -> (doc -> unit) -> unit
    val find_one : t -> ?selector:doc -> ?sort:doc -> ?fields:doc -> unit -> doc option
    val count : t -> ?selector:doc -> unit -> int
    val aggregate : t -> doc list -> doc list
    val distinct : t -> key:string -> ?selector:doc -> unit -> doc list
    val update : t -> ?multi:bool -> ?upsert:bool -> doc -> doc -> int

    type upsert_result = { number_affected : int; inserted_id : string option }

    val upsert : t -> ?multi:bool -> doc -> doc -> upsert_result
    val remove : t -> doc -> int

    val observe_changes :
      cursor ->
      ?added:(string -> doc -> unit) ->
      ?changed:(string -> doc -> string list -> unit) ->
      ?removed:(string -> unit) ->
      unit ->
      live_handle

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

  type cursor_kind = Cursor of Collection.cursor | Cursors of Collection.cursor list | With_total of string * Collection.cursor

  val cursor :
    Collection.t ->
    ?selector:doc ->
    ?sort:doc ->
    ?skip:int ->
    ?limit:int ->
    ?fields:doc ->
    unit ->
    Collection.cursor

  type publication = {
    user_id : string option;
    params : doc list;
  }

  val publish : string -> (publication -> cursor_kind) -> unit

  val publications : unit -> string list
  val method_names : unit -> string list

  val run_publication :
    string -> user_id:string option -> params:doc list -> on:(beat -> unit) -> live_handle

  val fence : (unit -> unit) -> unit

  module EJSON : sig
    val equals : ?key_order_sensitive:bool -> doc -> doc -> bool
    val clone : doc -> doc
  end
end

module Make (B : Burrow_core.Backend.S) : REACTIVE with type backend_collection = B.collection = struct
  type backend_collection = B.collection

  exception Error of { code : string; reason : string }

  let error ?(reason = "") code = raise (Error { code; reason })

  (* Lock discipline (multicore — the server runs one Eio domain per core): every module-global
     table in this functor is guarded by a short lock covering ONLY lookups and commits — never a
     user callback, never IO, never another non-leaf lock — so deadlock is impossible by shape.
     Handlers and observers always run OUTSIDE the locks. *)
  let with_lock m f =
    Mutex.lock m;
    match f () with
    | v ->
        Mutex.unlock m;
        v
    | exception e ->
        Mutex.unlock m;
        raise e

  (* guards _methods + _pubs (registration is cold; lookups are a few ns) *)
  let _reg_lock = Mutex.create ()

  (* ---- methods ---- *)
  type invocation = {
    user_id : string option;
    remote_ip : string option;
        (* the client's peer IP when the transport knows it — the Accounts auth methods rate-limit on
           it; [None] off-connection (direct [call]/[apply]) *)
    is_simulation : bool;
    login_session : string option;
    set_user_id : ?login_session:string -> string option -> unit;
        (* rebinds the CONNECTION's user for subsequent calls (a login method's job — Meteor's
           [this.setUserId]); a no-op off-connection (direct [call]/[apply], simulations) *)
  }

  type method_handler = invocation -> doc list -> doc

  let _methods : (string, method_handler) Hashtbl.t = Hashtbl.create 16

  let methods defs =
    with_lock _reg_lock (fun () -> List.iter (fun (n, h) -> Hashtbl.replace _methods n h) defs)

  let apply ?(user_id = None) ?(remote_ip = None) ?(is_simulation = false) ?(login_session = None)
      ?(set_user_id = fun ?login_session:_ _ -> ()) name
      (args : doc list) : doc =
    match with_lock _reg_lock (fun () -> Hashtbl.find_opt _methods name) with
    | None -> error ~reason:(Printf.sprintf "Method '%s' not found" name) "404"
    | Some h -> h { user_id; remote_ip; is_simulation; login_session; set_user_id } args (* the handler runs outside the lock *)

  (* the seeded-id provider — server glue (fennec.pulse.server) installs a per-method-call lookup so
     [Collection]'s id minting draws from the client's randomSeed streams (latency compensation: the
     stub and the handler mint the SAME insert ids and the optimistic doc converges with the real
     one). Default: none — normal random ids, one ref deref of cost. *)
  let _seeded_rng : (string -> (int -> int) option) ref = ref (fun _ -> None)
  let set_seeded_id_provider f = _seeded_rng := f

  (* the TYPED method layer: attach a handler to a shared Method.t value. A decode failure becomes a
     400 BEFORE the handler runs — the codec is the validation; the result encodes on the way out. *)
  let handle (m : ('a, 'r) Method.t) (f : invocation -> 'a -> 'r) : unit =
    methods
      [ ( Method.name m,
          fun inv params ->
            match Sift.decode_args (Method.args m) params with
            | Error e -> error "400" ~reason:("invalid arguments: " ^ e)
            | Ok a -> Sift.to_bson (Method.result m) (f inv a) ) ]

  let call ?(user_id = None) name args = apply ~user_id name args

  (* ---- ObjectID (pure; rng from minimongo's Id) ---- *)
  type id_generation = STRING | MONGO

  module ObjectID = struct
    type t = string

    let is_valid h =
      String.length h = 24
      && String.for_all
           (function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false)
           h

    let make ?hex () =
      match hex with
      | Some h -> if is_valid h then h else invalid_arg "ObjectID: invalid hex"
      | None -> Query.Id.object_id ()

    let to_hex_string t = t
    let equals a b = String.equal a b
  end

  (* ---- Collection ---- *)
  module Collection = struct
    type t = {
      backend : B.collection;
      uid : int; (* unique per handle *)
      name : string;
      id_generation : id_generation;
      transform : (doc -> doc) option;
    }

    (* a cursor's transform disposition — replaces a triple-state [(doc -> doc) option option] *)
    type cursor_transform = Inherit | Disable | Override of (doc -> doc)

    type cursor = {
      coll : t;
      q : Burrow_core.Backend.query;
      cur_transform : cursor_transform;
    }

    (* several server domains may create collections at the same time, one for each tenant perhaps *)
    let _uid_counter = Atomic.make 0

    let create ?(id_generation = STRING) ?transform ?name backend =
      let uid = Atomic.fetch_and_add _uid_counter 1 in
      (* an unnamed (or empty-named) collection gets a UNIQUE synthetic name: beats / the DDP wire need a collection identity — and unique-per-
         handle means two anonymous collections can never collide in a client's cache (the old ""
         sentinel made them all one wire identity). "_anon…" is reserved for this. *)
      let name = match name with Some s when s <> "" -> s | _ -> "_anon" ^ string_of_int uid in
      { backend; uid; name; id_generation; transform }

    let name c = c.name

    (* ids draw from the ambient seeded stream when a method call carries a randomSeed (latency
       compensation — the client stub mints the same ids), else from the normal RNG *)
    let new_id c =
      match (c.id_generation, !_seeded_rng c.name) with
      | STRING, rng -> Bson.String (Query.Id.random_id ?rng ())
      | MONGO, Some rng -> Bson.Object_id (String.init 24 (fun _ -> "0123456789abcdef".[rng 16]))
      | MONGO, None -> Bson.Object_id (Query.Id.object_id ())

    let mint_id c (d : doc) : string * doc =
      let kvs = Bson.fields d in
      let d = if List.mem_assoc "_id" kvs then d else Bson.Document (("_id", new_id c) :: kvs) in
      (Query.Diff.doc_id d, d)

    (* index ops delegate to the backend — the typed layer's boot reconcile drives these *)
    let ensure_index ?partial ?options c ~name ~keys ~unique ~sparse = B.ensure_index ?partial ?options c.backend ~name ~keys ~unique ~sparse
    let drop_index c ~name = B.drop_index c.backend ~name
    let index_names c = B.index_names c.backend
    let ensure_validator c v = B.ensure_validator c.backend v

    let insert_many c docs =
      let docs = List.map (mint_id c) docs in
      ignore (B.insert_many c.backend (List.map snd docs));
      List.map fst docs

    let insert c (d : doc) : string =
      let _id, d = mint_id c d in
      ignore (B.insert c.backend d);
      _id

    let effective_transform (cur : cursor) =
      match cur.cur_transform with Inherit -> cur.coll.transform | Disable -> None | Override f -> Some f

    let apply_tf cur d =
      match effective_transform cur with Some f -> f d | None -> d

    (* A limit is how many documents there may be, so with zero there are none. A database takes zero for "no limit", and a
       browser that may choose the size of its window would get everything. *)
    let find c ?(selector = Bson.Document []) ?(sort = Bson.Document [])
        ?(skip = 0) ?limit ?(fields = Bson.Document []) ?(transform = Inherit) () : cursor =
      let selector, limit =
        match limit with None -> (selector, 0) | Some n when n > 0 -> (selector, n) | Some _ -> (Filter.(to_bson none), 0)
      in
      {
        coll = c;
        q = Burrow_core.Backend.query ~selector ~sort ~skip:(max 0 skip) ~limit ~fields ();
        cur_transform = transform;
      }

    let raw_fetch (cur : cursor) = B.find cur.coll.backend cur.q
    let fetch cur = List.map (apply_tf cur) (raw_fetch cur)
    let map cur f = List.map f (fetch cur)
    let for_each cur f = List.iter f (fetch cur)

    let find_one c ?(selector = Bson.Document []) ?(sort = Bson.Document [])
        ?(fields = Bson.Document []) () =
      let cur = find c ~selector ~sort ~limit:1 ~fields () in
      match fetch cur with x :: _ -> Some x | [] -> None

    let count c ?(selector = Bson.Document []) () = B.count c.backend selector

    (* one-shot; rows are computed, so the collection transform is NOT applied. The database resolves $lookup and its like *)
    let aggregate c pipeline = B.aggregate c.backend pipeline
    let distinct c ~key ?(selector = Bson.Document []) () = B.distinct c.backend key selector

    (* A document that an update inserts gets an ObjectId from the database, also where the ids are texts, and whoever looks
       for that text does not find it. So it gets its id here, as every other one, unless the selector or the change has one. *)
    let with_new_id c sel m =
      let rec is_in_selector = function
        | Bson.Document clauses ->
            List.exists
              (function
                | "_id", Bson.Document ((op, _) :: _) when Bson.is_operator_key op -> op = "$eq"
                | "_id", _ -> true
                | "$and", Bson.Array parts -> List.exists is_in_selector parts
                | _ -> false)
              clauses
        | _ -> false
      in
      match m with
      | Bson.Document operators
        when List.exists (fun (name, _) -> Bson.is_operator_key name) operators
             && not (is_in_selector sel || List.exists (fun (_, fields) -> Bson.get fields "_id" <> None) operators) ->
          let on_insert = Option.fold ~none:[] ~some:Bson.fields (List.assoc_opt "$setOnInsert" operators) in
          Bson.Document (List.remove_assoc "$setOnInsert" operators @ [ ("$setOnInsert", Bson.Document (("_id", new_id c) :: on_insert)) ])
      | _ -> m

    let update c ?(multi = false) ?(upsert = false) sel m =
      B.update c.backend ~multi ~upsert sel (if upsert then with_new_id c sel m else m)

    type upsert_result = { number_affected : int; inserted_id : string option }

    let upsert c ?(multi = false) sel m =
      let change : Burrow_core.Backend.write =
        match with_new_id c sel m with
        | Bson.Document ((name, _) :: _) as document when not (Bson.is_operator_key name) -> Replace { selector = sel; document; upsert = true }
        | change -> Update { selector = sel; change; multi; upsert = true; filters = [] }
      in
      match B.write c.backend [ change ] with
      | { upserted = (_, id) :: _; _ } -> { number_affected = 1; inserted_id = Some (Query.Diff.id_to_string id) }
      | { matched; _ } -> { number_affected = matched; inserted_id = None }

    let remove c sel = B.remove c.backend sel

    let observe_changes (cur : cursor) ?(added = fun _ _ -> ())
        ?(changed = fun _ _ _ -> ()) ?(removed = fun _ -> ()) () : live_handle =
      let h = B.observe_changes cur.coll.backend cur.q ~added ~changed ~removed in
      { stop = h.Burrow_core.Backend.stop }

    (* The full Meteor callback family — added/addedAt, changed/changedAt, removed/removedAt,
       movedTo — at the in-process API (the DDP wire stays unordered, exactly like Meteor's own
       server: per the DDP spec the ordered messages "are not currently used by Meteor"; clients
       re-sort in minimongo). transform is applied to documents handed to callbacks.
       The database tells what becomes of a document, and not at which place: for that the sorted
       window is fetched again and compared (pure). *)
    let rec observe (cur : cursor) ?(added = fun _ -> ()) ?(changed = fun _ _ -> ())
        ?(removed = fun _ -> ()) ?added_at ?changed_at ?removed_at ?moved_to () : live_handle =
      let tf d = apply_tf cur d in
      match (added_at, changed_at, removed_at, moved_to) with
      | None, None, None, None ->
          let h =
            B.observe cur.coll.backend cur.q
              ~added:(fun d -> added (tf d))
              ~changed:(fun d was -> changed (tf d) (tf was))
              ~removed:(fun d -> removed (tf d))
          in
          { stop = h.Burrow_core.Backend.stop }
      | _ ->
          observe_places cur ~tf ~added ~changed ~removed
            ~added_at:(Option.value added_at ~default:(fun _ _ _ -> ()))
            ~changed_at:(Option.value changed_at ~default:(fun _ _ _ -> ()))
            ~removed_at:(Option.value removed_at ~default:(fun _ _ -> ()))
            ~moved_to:(Option.value moved_to ~default:(fun _ _ _ _ -> ()))

    and observe_places cur ~tf ~added ~changed ~removed ~added_at ~changed_at ~removed_at ~moved_to =
      let snap () = List.map (fun d -> (Query.Diff.doc_id d, d)) (raw_fetch cur) in
      let order = ref [] and prev = ref [] in
      let index_in lst id =
        let rec go i = function
          | [] -> -1
          | x :: _ when x = id -> i
          | _ :: tl -> go (i + 1) tl
        in
        go 0 lst
      in
      let index_of id = index_in !order id in
      let begin_with nw =
        order := List.map fst nw;
        prev := nw;
        List.iteri (fun i (_, d) -> added (tf d); added_at (tf d) i None) nw
      in
      let tell nw =
        let nw_order = List.map fst nw in
        Ordered.diff ~old_list:!prev ~new_list:nw
          ~added_before:(fun id _ before ->
            (match List.assoc_opt id nw with
             | Some d ->
                 order := nw_order;
                 added (tf d);
                 added_at (tf d) (index_of id) before
             | None -> ()))
          ~changed:(fun id _ _ ->
            match (List.assoc_opt id nw, List.assoc_opt id !prev) with
            | Some d, Some o ->
                changed (tf d) (tf o);
                changed_at (tf d) (tf o) (index_in nw_order id)
            | Some d, None ->
                changed (tf d) (tf d);
                changed_at (tf d) (tf d) (index_in nw_order id)
            | _ -> ())
          ~moved_before:(fun id before ->
            (* from = the doc's index in the PRE-move order, to = in the post-move order *)
            let from = index_of id in
            order := nw_order;
            match List.assoc_opt id nw with
            | Some d -> moved_to (tf d) from (index_in nw_order id) before
            | None -> ())
          ~removed:(fun id ->
            match List.assoc_opt id !prev with
            | Some o ->
                let idx = index_of id in
                order := List.filter (fun x -> x <> id) !order;
                removed (tf o);
                removed_at (tf o) idx
            | None -> ());
        prev := nw
      in
      (* The window is read anew once all that a write or a transaction has changed is told, and by one at a time: whoever comes
         meanwhile leaves word that it has to be read once more. That is also all that comes of the documents which the backend tells of
         at first. *)
      let asked = Atomic.make 1 in
      let rec read tell_them =
        let seen = Atomic.get asked in
        (try tell_them (snap ()) with e -> Atomic.set asked 0; raise e);
        if Atomic.fetch_and_add asked (-seen) > seen then read tell
      in
      let happened () = if Atomic.fetch_and_add asked 1 = 0 then B.fence cur.coll.backend (fun () -> read tell) in
      let h =
        B.observe_changes cur.coll.backend cur.q
          ~added:(fun _ _ -> happened ())
          ~changed:(fun _ _ _ -> happened ())
          ~removed:(fun _ -> happened ())
      in
      (try read begin_with with e -> h.Burrow_core.Backend.stop (); raise e);
      { stop = h.Burrow_core.Backend.stop }

    (* NO allow/deny, deliberately: client writes go through METHODS, full stop — the one blessed
       path. Rule machinery for direct client mutations is the part of Meteor its own community
       regretted; fennec never ships it. *)
  end

  (* ---- publications ---- *)
  type cursor_kind =
    | Cursor of Collection.cursor
    | Cursors of Collection.cursor list
    | With_total of string * Collection.cursor

  type publication = {
    user_id : string option;
    params : doc list;
  }

  let cursor coll ?selector ?sort ?skip ?limit ?fields () = Collection.find coll ?selector ?sort ?skip ?limit ?fields ()

  let _pubs : (string, publication -> cursor_kind) Hashtbl.t = Hashtbl.create 16
  let publish name f = with_lock _reg_lock (fun () -> Hashtbl.replace _pubs name f)
  let publications () = with_lock _reg_lock (fun () -> Hashtbl.fold (fun k _ acc -> k :: acc) _pubs [])
  let method_names () = with_lock _reg_lock (fun () -> Hashtbl.fold (fun k _ acc -> k :: acc) _methods [])

  (* the collections that subscriptions observe, by uid, and how many do: a fence has to know whom to ask *)
  let _live_lock = Mutex.create ()
  let _live : (int, B.collection * int) Hashtbl.t = Hashtbl.create 16

  let count_live (c : Collection.t) change =
    with_lock _live_lock (fun () ->
        let n = change + Option.fold ~none:0 ~some:snd (Hashtbl.find_opt _live c.uid) in
        if n = 0 then Hashtbl.remove _live c.uid else Hashtbl.replace _live c.uid (c.backend, n))

  (* Begins to observe, and returns what ends that. *)
  let observe_live c begin_ =
    count_live c 1;
    match begin_ () with
    | exception e -> count_live c (-1); raise e
    | { Burrow_core.Backend.stop } ->
        let over = Atomic.make false in
        fun () -> if not (Atomic.exchange over true) then begin stop (); count_live c (-1) end

  let observe_cursor ~on (cur : Collection.cursor) =
    let collection = cur.coll.name in
    observe_live cur.coll (fun () ->
        B.observe_changes cur.coll.backend cur.q
          ~added:(fun id fields -> on (Added { collection; id; fields = Bson.fields fields }))
          ~changed:(fun id fields cleared -> on (Changed { collection; id; fields = Bson.fields fields; cleared }))
          ~removed:(fun id -> on (Removed { collection; id })))

  (* how many there are in all, beside a part of them: one document of its own, by the name of the subscription *)
  let observe_total ~on id (cur : Collection.cursor) =
    let is_told = ref false in
    observe_live cur.coll (fun () ->
        B.observe_count cur.coll.backend cur.q.selector (fun n ->
            let fields = Publication.total n and collection = Publication.totals in
            on (if !is_told then Changed { collection; id; fields; cleared = [] } else Added { collection; id; fields });
            is_told := true))

  let run_publication name ~user_id ~params ~on : live_handle =
    match with_lock _reg_lock (fun () -> Hashtbl.find_opt _pubs name) with
    | None -> { stop = ignore }
    | Some f ->
        let begun = ref [] in
        let stop () = List.iter (fun stop -> stop ()) !begun in
        let observe cur = begun := observe_cursor ~on cur :: !begun in
        (try match f { user_id; params } with
         | Cursor c -> observe c
         | Cursors cs -> List.iter observe cs
         | With_total (id, c) -> observe c; begun := observe_total ~on id c :: !begun
         with e -> stop (); raise e);
        { stop }

  let fence k =
    match with_lock _live_lock (fun () -> Hashtbl.fold (fun _ (backend, _) all -> backend :: all) _live []) with
    | [] -> k ()
    | live ->
        let left = Atomic.make (List.length live) in
        List.iter (fun backend -> B.fence backend (fun () -> if Atomic.fetch_and_add left (-1) = 1 then k ())) live

  (* ---- EJSON structural ops (pure) ---- *)
  module EJSON = struct
    let rec clone : doc -> doc = function
      | Bson.Document kvs -> Bson.Document (List.map (fun (k, v) -> (k, clone v)) kvs)
      | Bson.Array xs -> Bson.Array (List.map clone xs)
      | x -> x

    let rec equals ?(key_order_sensitive = false) (a : doc) (b : doc) : bool =
      match (a, b) with
      | Bson.Document x, Bson.Document y ->
          if key_order_sensitive then
            List.length x = List.length y
            && List.for_all2
                 (fun (k1, v1) (k2, v2) -> k1 = k2 && equals ~key_order_sensitive v1 v2)
                 x y
          else
            List.length x = List.length y
            && List.for_all
                 (fun (k, v) ->
                   match List.assoc_opt k y with
                   | Some v2 -> equals ~key_order_sensitive v v2
                   | None -> false)
                 x
      | Bson.Array xs, Bson.Array ys ->
          List.length xs = List.length ys
          && List.for_all2 (equals ~key_order_sensitive) xs ys
      | _ -> a = b
  end
end

(* the in-memory instance — pure, also compiles to JavaScript *)
module Mini = Make (Burrow_core.Memory)
