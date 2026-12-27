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
type ground = { still : unit -> bool; leave : unit -> unit }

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
    stands_on : (changed:(unit -> unit) -> ground) -> unit;
  }

  val publish : string -> (publication -> cursor_kind) -> unit

  val publications : unit -> string list
  val method_names : unit -> string list
  val is_publication : string -> bool
  val is_method : string -> bool

  val run_publication :
    ?stands_on:((changed:(unit -> unit) -> ground) -> unit) -> string -> user_id:string option -> params:doc list -> on:(beat -> unit) -> live_handle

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
    stands_on : (changed:(unit -> unit) -> ground) -> unit;
  }

  let cursor coll ?selector ?sort ?skip ?limit ?fields () = Collection.find coll ?selector ?sort ?skip ?limit ?fields ()

  let _pubs : (string, publication -> cursor_kind) Hashtbl.t = Hashtbl.create 16
  let publish name f = with_lock _reg_lock (fun () -> Hashtbl.replace _pubs name f)
  let publications () = with_lock _reg_lock (fun () -> Hashtbl.fold (fun k _ acc -> k :: acc) _pubs [])
  let method_names () = with_lock _reg_lock (fun () -> Hashtbl.fold (fun k _ acc -> k :: acc) _methods [])
  let is_publication name = with_lock _reg_lock (fun () -> Hashtbl.mem _pubs name)
  let is_method name = with_lock _reg_lock (fun () -> Hashtbl.mem _methods name)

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
        match cur.cur_transform with
        | Inherit | Disable ->
          B.observe_changes cur.coll.backend cur.q
            ~added:(fun id fields -> on (Added { collection; id; fields = Bson.fields fields }))
            ~changed:(fun id fields cleared -> on (Changed { collection; id; fields = Bson.fields fields; cleared }))
            ~removed:(fun id -> on (Removed { collection; id }))
        | Override show ->
          (* what it hides may have changed too, so both are made and compared *)
          let id = Query.Diff.doc_id in
          B.observe cur.coll.backend cur.q
            ~added:(fun doc -> on (Added { collection; id = id doc; fields = Bson.fields (Query.Diff.fields_without_id (show doc)) }))
            ~changed:(fun doc was ->
              match Query.Diff.diff_fields ~old_doc:(show was) ~new_doc:(show doc) with
              | [], [] -> ()
              | fields, cleared -> on (Changed { collection; id = id doc; fields; cleared }))
            ~removed:(fun doc -> on (Removed { collection; id = id doc })))

  (* how many there are in all, beside a part of them: one document of its own, by the name of the subscription *)
  let observe_total ~on id (cur : Collection.cursor) =
    let is_told = ref false in
    observe_live cur.coll (fun () ->
        B.observe_count cur.coll.backend cur.q.selector (fun n ->
            let fields = Publication.total n and collection = Publication.totals in
            on (if !is_told then Changed { collection; id; fields; cleared = [] } else Added { collection; id; fields });
            is_told := true))

  let run_publication ?(stands_on = ignore) name ~user_id ~params ~on : live_handle =
    match with_lock _reg_lock (fun () -> Hashtbl.find_opt _pubs name) with
    | None -> { stop = ignore }
    | Some f ->
        let begun = ref [] in
        let stop () = List.iter (fun stop -> stop ()) !begun in
        let observe cur = begun := observe_cursor ~on cur :: !begun in
        (try match f { user_id; params; stands_on } with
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

let%fixture doc kvs = Bson.Document kvs
let%fixture geti d k = match Bson.get d k with Some (Bson.Int n) -> Some n | _ -> None
let%fixture coll ?id_generation ?transform name = Mini.Collection.create ?id_generation ?transform ~name (Minimongo.create ())

(* ── CRUD ── *)
let%test "insert returns an _id; count; find_one" =
  let t = coll "tasks" in
  let id = Mini.Collection.insert t (doc [ ("n", Bson.int 1) ]) in
  String.length id > 0
  && Mini.Collection.count t () = 1
  && (match Mini.Collection.find_one t ~selector:(doc [ ("_id", Bson.String id) ]) () with
      | Some d -> geti d "n" = Some 1
      | None -> false)

let%test "update is applied" =
  let t = coll "u" in
  let id = Mini.Collection.insert t (doc [ ("n", Bson.int 1) ]) in
  let _ = Mini.Collection.update t (doc [ ("_id", Bson.String id) ]) (doc [ ("$set", doc [ ("n", Bson.int 2) ]) ]) in
  (match Mini.Collection.find_one t ~selector:(doc [ ("_id", Bson.String id) ]) () with
   | Some d -> geti d "n" = Some 2
   | None -> false)

(* ── query options ── *)
let%test "sort + skip + limit window" =
  let t = coll "s" in
  List.iter (fun n -> ignore (Mini.Collection.insert t (doc [ ("n", Bson.int n) ]))) [ 30; 10; 20 ];
  List.filter_map (fun d -> geti d "n") (Mini.Collection.fetch (Mini.Collection.find t ~sort:(doc [ ("n", Bson.int 1) ]) ~skip:1 ~limit:1 ()))
  = [ 20 ]

let%test "projection keeps a field, drops the rest" =
  let t = coll "p" in
  let id = Mini.Collection.insert t (doc [ ("n", Bson.int 1); ("secret", Bson.String "x") ]) in
  match Mini.Collection.fetch (Mini.Collection.find t ~selector:(doc [ ("_id", Bson.String id) ]) ~fields:(doc [ ("n", Bson.int 1) ]) ()) with
  | [ d ] -> geti d "n" = Some 1 && Bson.get d "secret" = None
  | _ -> false

(* ── upsert / idGeneration / transform ── *)
let%test "upsert reports number_affected and inserted_id" =
  let r = Mini.Collection.upsert (coll "up") (doc [ ("room", Bson.int 5) ]) (doc [ ("$set", doc [ ("hit", Bson.Bool true) ]) ]) in
  r.Mini.Collection.number_affected = 1 && r.Mini.Collection.inserted_id <> None

let%test "what an upsert inserts has an id as any other document, by which it is found" =
  let is_found ?id_generation in_db =
    let t = coll ?id_generation "up_id" in
    let room n = doc [ ("room", Bson.int n) ] and hit n = doc [ ("$set", doc [ ("hit", Bson.int n) ]); ("$setOnInsert", doc [ ("new", Bson.Bool true) ]) ] in
    let first = Mini.Collection.upsert t (room 5) (hit 1) in
    let again = Mini.Collection.upsert t (room 5) (hit 2) in
    let id = Option.get first.Mini.Collection.inserted_id in
    again.Mini.Collection.number_affected = 1 && again.Mini.Collection.inserted_id = None
    && Option.map (fun d -> List.sort compare (Bson.fields d)) (Mini.Collection.find_one t ~selector:(doc [ ("_id", in_db id) ]) ())
       = Some [ ("_id", in_db id); ("hit", Bson.int 2); ("new", Bson.Bool true); ("room", Bson.int 5) ]
  in
  is_found (fun id -> Bson.String id) && is_found ~id_generation:Mini.MONGO (fun id -> Bson.Object_id id)

let%test "an upsert whose selector names the id, or whose change does, takes that one" =
  let t = coll "up_named" in
  let made sel m = (Mini.Collection.upsert t sel m).Mini.Collection.inserted_id in
  let seen = doc [ ("$set", doc [ ("seen", Bson.Bool true) ]) ] and equal id = doc [ ("_id", doc [ ("$eq", Bson.str id) ]) ] in
  made (doc [ ("_id", Bson.str "a") ]) seen = Some "a"
  && made (doc [ ("n", Bson.int 2) ]) (doc [ ("$setOnInsert", doc [ ("_id", Bson.str "b") ]) ]) = Some "b"
  && made (equal "c") seen = Some "c"
  && made (doc [ ("$and", Bson.array [ doc [ ("n", Bson.int 4) ]; equal "d" ]) ]) seen = Some "d"
  && made (doc [ ("n", Bson.int 5) ]) (doc [ ("_id", Bson.str "e"); ("n", Bson.int 5) ]) = Some "e"
  && Mini.Collection.count t () = 5

let%test "an upsert that changes nothing has found its documents all the same" =
  let t = coll "up_same" in
  let ids = Mini.Collection.insert_many t [ doc [ ("room", Bson.int 5) ]; doc [ ("room", Bson.int 5); ("_id", Bson.str "mine") ] ] in
  let again = Mini.Collection.upsert t ~multi:true (doc [ ("room", Bson.int 5) ]) (doc [ ("$set", doc [ ("room", Bson.int 5) ]) ]) in
  List.nth ids 1 = "mine" && again = { Mini.Collection.number_affected = 2; inserted_id = None }
  && List.sort compare (List.map Query.Diff.doc_id (Mini.Collection.fetch (Mini.Collection.find t ()))) = List.sort compare ids

let%test "STRING idGeneration mints a 17-char _id" =
  String.length (Mini.Collection.insert (coll "sc") (doc [ ("a", Bson.int 1) ])) = 17

let%test "MONGO idGeneration mints a 24-hex _id" =
  String.length (Mini.Collection.insert (coll ~id_generation:Mini.MONGO "mc") (doc [ ("a", Bson.int 1) ])) = 24

let%test "collection transform applies; per-cursor transform:None disables it" =
  let tag = function Bson.Document kvs -> Bson.Document (("seen", Bson.Bool true) :: kvs) | x -> x in
  let t = coll ~transform:tag "tc" in
  let _ = Mini.Collection.insert t (doc [ ("a", Bson.int 1) ]) in
  (match Mini.Collection.find_one t () with Some d -> Bson.get d "seen" = Some (Bson.Bool true) | None -> false)
  && (match Mini.Collection.fetch (Mini.Collection.find t ~transform:Mini.Collection.Disable ()) with d :: _ -> Bson.get d "seen" = None | [] -> false)

(* ── observe ── *)
let%test "observe_changes: added, changed, removed-on-move-out" =
  let t = coll "oc" in
  let _ = Mini.Collection.insert t (doc [ ("_id", Bson.String "k"); ("room", Bson.int 1); ("v", Bson.int 1) ]) in
  let log = ref [] in
  let h =
    Mini.Collection.observe_changes
      (Mini.Collection.find t ~selector:(doc [ ("room", Bson.int 1) ]) ())
      ~added:(fun id _ -> log := ("add:" ^ id) :: !log)
      ~changed:(fun id _ _ -> log := ("chg:" ^ id) :: !log)
      ~removed:(fun id -> log := ("rem:" ^ id) :: !log) ()
  in
  let initial = !log = [ "add:k" ] in
  let _ = Mini.Collection.update t (doc [ ("_id", Bson.String "k") ]) (doc [ ("$set", doc [ ("v", Bson.int 2) ]) ]) in
  let changed = match !log with x :: _ -> x = "chg:k" | _ -> false in
  let _ = Mini.Collection.update t (doc [ ("_id", Bson.String "k") ]) (doc [ ("$set", doc [ ("room", Bson.int 9) ]) ]) in
  let removed = match !log with x :: _ -> x = "rem:k" | _ -> false in
  h.stop ();
  initial && changed && removed

(* ── publications ── *)
(* what a client has of a publication, and what ends its subscription *)
let%fixture client ?(user_id = None) ?(params = []) name =
  let docs = Hashtbl.create 8 in
  let on = function
    | Added { id; fields; _ } -> Hashtbl.replace docs id fields
    | Changed { id; fields; cleared; _ } ->
        let kept = List.filter (fun (name, _) -> not (List.mem name cleared || List.mem_assoc name fields)) (Hashtbl.find docs id) in
        Hashtbl.replace docs id (kept @ fields)
    | Removed { id; _ } -> Hashtbl.remove docs id
  in
  (docs, Mini.run_publication name ~user_id ~params ~on)

let%fixture ids docs = List.sort compare (List.of_seq (Hashtbl.to_seq_keys docs))

let%test "a publication sends what is there, and then what comes" =
  let feed = coll "feed" in
  let add id = ignore (Mini.Collection.insert feed (doc [ ("_id", Bson.str id) ])) in
  add "a";
  Mini.publish "feed_pub" (fun _ -> Mini.Cursor (Mini.cursor feed ()));
  let docs, live = client "feed_pub" in
  let begun = ids docs in
  add "b";
  live.stop ();
  add "c";
  begun = [ "a" ] && ids docs = [ "a"; "b" ]

let%test "a publication sends what its own transform makes of a document, and is silent about a change that it hides" =
  let c = coll "shown" in
  let set id field value = ignore (Mini.Collection.update c (doc [ ("_id", Bson.str id) ]) (doc [ ("$set", doc [ (field, value) ]) ])) in
  ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str "a"); ("name", Bson.str "Ada"); ("mail", Bson.str "ada@x") ]));
  let show d = if Bson.get d "open" = Some (Bson.Bool true) then d else Bson.doc (List.filter (fun (name, _) -> name <> "mail") (Bson.fields d)) in
  Mini.publish "shown_pub" (fun _ -> Mini.Cursor (Mini.Collection.find c ~transform:(Override show) ()));
  let told = ref [] in
  let live = Mini.run_publication "shown_pub" ~user_id:None ~params:[] ~on:(fun beat -> told := beat :: !told) in
  set "a" "mail" (Bson.str "new@x");
  set "a" "open" (Bson.Bool true);
  set "a" "open" (Bson.Bool false);
  live.stop ();
  let collection = "shown" and id = "a" in
  List.rev !told
  = [ Added { collection; id; fields = [ ("name", Bson.str "Ada") ] };
      Changed { collection; id; fields = [ ("mail", Bson.str "new@x"); ("open", Bson.Bool true) ]; cleared = [] };
      Changed { collection; id; fields = [ ("open", Bson.Bool false) ]; cleared = [ "mail" ] } ]

let%test "publish projection hides a field, including after a live update" =
  let pf = coll "pf" in
  let id = Mini.Collection.insert pf (doc [ ("n", Bson.int 1); ("hush", Bson.String "x") ]) in
  Mini.publish "pf_pub" (fun _ -> Mini.Cursor (Mini.cursor pf ~fields:(doc [ ("n", Bson.int 1) ]) ()));
  let docs, live = client "pf_pub" in
  let begun = Hashtbl.find docs id in
  ignore (Mini.Collection.update pf (doc [ ("_id", Bson.String id) ]) (doc [ ("$set", doc [ ("hush", Bson.String "y"); ("n", Bson.int 2) ]) ]));
  live.stop ();
  begun = [ ("n", Bson.int 1) ] && Hashtbl.find docs id = [ ("n", Bson.int 2) ]

(* ── methods (THE client write path — no allow/deny in fennec, by decree) / ObjectID / EJSON ── *)
let%test "call runs a registered method" =
  Mini.methods [ ("sum", fun _ args -> match args with [ Bson.Int a; Bson.Int b ] -> Bson.Int (a + b) | _ -> Bson.Null) ];
  Mini.call "sum" [ Bson.Int 2; Bson.Int 3 ] = Bson.Int 5

let%test "methods: the invocation carries user_id and can rebind it via set_user_id" =
  Mini.methods
    [ ("whoami", fun inv _ -> (match inv.Mini.user_id with Some u -> Bson.str u | None -> Bson.Null));
      ("login", fun inv _ -> inv.Mini.set_user_id (Some "alice"); Bson.Bool true) ];
  let rebound = ref None in
  let anon = Mini.call "whoami" [] = Bson.Null in
  let as_user = Mini.apply ~user_id:(Some "u1") "whoami" [] = Bson.str "u1" in
  let _ = Mini.apply ~set_user_id:(fun ?login_session:_ u -> rebound := u) "login" [] in
  anon && as_user && !rebound = Some "alice"

(* ── the typed method layer: one shared value; the codec IS the validation ── *)
let%test "typed methods: handle decodes args + encodes result; a malformed call is a 400 BEFORE the handler" =
  let m = Method.define "typed_sum" ~args:(Sift.a2 Sift.int Sift.int) ~result:Sift.int in
  let ran = ref 0 in
  Mini.handle m (fun _ (a, b) ->
      incr ran;
      a + b);
  let ok = Mini.call "typed_sum" [ Bson.int 2; Bson.int 40 ] = Bson.Int 42 in
  let bad = try ignore (Mini.call "typed_sum" [ Bson.str "x" ]); None with Mini.Error { code; _ } -> Some code in
  ok && bad = Some "400" && !ran = 1

let%test "ObjectID make / validate / reject" =
  let o = Mini.ObjectID.make () in
  String.length (Mini.ObjectID.to_hex_string o) = 24
  && Mini.ObjectID.make ~hex:o () = o
  && not (Mini.ObjectID.is_valid "nope")

let%test "EJSON clone + key-order-insensitive equals" =
  let v = doc [ ("a", Bson.int 1); ("b", Bson.Array [ Bson.int 1; Bson.int 2 ]) ] in
  Mini.EJSON.equals (Mini.EJSON.clone v) v
  && Mini.EJSON.equals (doc [ ("a", Bson.int 1); ("b", Bson.int 2) ]) (doc [ ("b", Bson.int 2); ("a", Bson.int 1) ])

(* ── parameterized publications: the publication closure receives the subscription's params ── *)
let%test "a publication receives its subscription params (parameterized cursor)" =
  let posts = coll "posts_param" in
  let _ = Mini.Collection.insert posts (doc [ ("room", Bson.int 1); ("t", Bson.String "a") ]) in
  let _ = Mini.Collection.insert posts (doc [ ("room", Bson.int 2); ("t", Bson.String "b") ]) in
  Mini.publish "byroom" (fun pub ->
      match pub.Mini.params with
      | [ Bson.Document [ ("room", r) ] ] -> Mini.Cursor (Mini.cursor posts ~selector:(doc [ ("room", r) ]) ())
      | _ -> Mini.Cursor (Mini.cursor posts ()));
  (* run with room=1: only the room-1 doc is replayed as an Added beat *)
  let seen = ref [] in
  let h =
    Mini.run_publication "byroom" ~user_id:None ~params:[ Bson.Document [ ("room", Bson.int 1) ] ]
      ~on:(function Added { fields; _ } -> seen := fields :: !seen | _ -> ())
  in
  h.stop ();
  match !seen with [ fields ] -> List.assoc_opt "room" fields = Some (Bson.Int 1) | _ -> false

let%test "a publication receives the native Accounts user_id" =
  let owned = coll "owned_by_user" in
  ignore (Mini.Collection.insert owned (doc [ ("owner", Bson.String "u1"); ("label", Bson.String "mine") ]));
  ignore (Mini.Collection.insert owned (doc [ ("owner", Bson.String "u2"); ("label", Bson.String "theirs") ]));
  Mini.publish "owned_by_me" (fun pub ->
      match pub.Mini.user_id with
      | None -> Mini.Cursors []
      | Some user_id -> Mini.Cursor (Mini.Collection.find owned ~selector:(doc [ ("owner", Bson.String user_id) ]) ()));
  let seen = ref [] in
  let h =
    Mini.run_publication "owned_by_me" ~user_id:(Some "u1") ~params:[]
      ~on:(function
        | Added { fields; _ } -> (
          match List.assoc_opt "label" fields with Some (Bson.String label) -> seen := label :: !seen | _ -> ())
        | _ -> ())
  in
  h.stop ();
  let seen_anon = ref [] in
  let h =
    Mini.run_publication "owned_by_me" ~user_id:None ~params:[]
      ~on:(function
        | Added { fields; _ } -> seen_anon := fields :: !seen_anon
        | _ -> ())
  in
  h.stop ();
  !seen = [ "mine" ] && !seen_anon = []

(* ── many who observe the same ── *)
let%test "each subscription to the same query hears of a write, a late one of what is there, and one that ends leaves the others" =
  let c = coll "same" in
  let add id = ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str id) ])) in
  Mini.publish "same_p" (fun _ -> Mini.Cursor (Mini.Collection.find c ()));
  let first, one = client "same_p" and second, two = client "same_p" in
  add "a";
  let late, three = client "same_p" in
  let begun = ids late in
  one.stop ();
  one.stop ();
  add "b";
  two.stop ();
  three.stop ();
  ids first = [ "a" ] && ids second = [ "a"; "b" ] && begun = [ "a" ] && ids late = [ "a"; "b" ]

let%test "of queries that are nearly the same each shows what it asks for" =
  let c = coll "near" in
  let quoted = {|b",r:"c|} in
  List.iter
    (fun (id, at, rank, name) -> ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str id); ("at", Bson.float at); ("rank", Bson.int rank); ("name", Bson.str name) ])))
    [ ("early", 1766563300.25, 2, "a"); ("late", 1766563300.75, 1, quoted) ];
  let show query =
    Mini.publish "near_p" (fun _ -> Mini.Cursor query);
    let docs, live = client "near_p" in
    (live, ids docs)
  in
  let since at = Mini.Collection.find c ~selector:(doc [ ("at", doc [ ("$gte", Bson.float at) ]) ]) () in
  let first_by fields = Mini.Collection.find c ~sort:(doc (List.map (fun f -> (f, Bson.int 1)) fields)) ~limit:1 () in
  let named fields = Mini.Collection.find c ~selector:(doc (List.map (fun (f, v) -> (f, Bson.str v)) fields)) () in
  let shown =
    List.map show
      [ since 1766563300.; since 1766563300.5; first_by [ "at"; "rank" ]; first_by [ "rank"; "at" ]; named [ ("name", "b"); ("r", "c") ]; named [ ("name", quoted) ] ]
  in
  List.iter (fun ((h : live_handle), _) -> h.stop ()) shown;
  List.map snd shown = [ [ "early"; "late" ]; [ "late" ]; [ "early" ]; [ "late" ]; []; [ "late" ] ]

(* A database that tells later, when it is let go. *)
module%fixture Later () = struct
  include Burrow_core.Memory

  let on_their_way = ref []
  let fence _ f = on_their_way := f :: !on_their_way
  let let_go () = match !on_their_way with f :: rest -> on_their_way := rest; f () | [] -> ()
end

let%test "a fence waits for each collection that somebody observes, and for no other" =
  let module Late = Later () in
  let module R = Make (Late) in
  let publish name = R.publish name (fun _ -> R.Cursor (R.cursor (R.Collection.create ~name (Minimongo.create ())) ())) in
  let subscribe name = R.run_publication name ~user_id:None ~params:[] ~on:ignore in
  let opened = ref 0 in
  let fence () = R.fence (fun () -> incr opened) in
  List.iter publish [ "a"; "b" ];
  fence ();
  let nobody = !opened = 1 in
  let a = subscribe "a" and again = subscribe "a" and b = subscribe "b" in
  again.stop ();
  again.stop ();
  fence ();
  Late.let_go ();
  let one = !opened = 1 in
  Late.let_go ();
  let both = !opened = 2 in
  a.stop ();
  b.stop ();
  fence ();
  nobody && one && both && !opened = 3

let%test "a publication of which one part fails leaves none of the others behind" =
  let module Late = Later () in
  let module R = Make (Late) in
  let part fields = R.cursor (R.Collection.create (Minimongo.create ())) ~fields () in
  let refused = doc [ ("a", Bson.int 1); ("b", Bson.int 0) ] in
  R.publish "parts" (fun _ -> R.Cursors [ part (doc []); part refused ]);
  let opened = ref false in
  match R.run_publication "parts" ~user_id:None ~params:[] ~on:ignore with
  | _ -> false
  | exception Burrow_core.Refused.Refused _ -> R.fence (fun () -> opened := true); !opened

let%test "collections: two anonymous collections get distinct synthetic names (no \"\" wire collision)" =
  let a = Mini.Collection.create (Minimongo.create ()) and b = Mini.Collection.create (Minimongo.create ()) in
  let na = Mini.Collection.name a and nb = Mini.Collection.name b in
  na <> nb && na <> "" && nb <> ""

let%test "whoever subscribes in another domain while there are writes sees all of them" =
  let c = coll "storm" in
  for k = 0 to 19 do
    ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str (string_of_int k)) ]))
  done;
  Mini.publish "storm_p" (fun _ -> Mini.Cursor (Mini.Collection.find c ()));
  let writing = Atomic.make true in
  let writer =
    Domain.spawn (fun () ->
        for k = 20 to 119 do
          ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str (string_of_int k)) ]))
        done;
        Atomic.set writing false)
  in
  (* 3 domains subscribe to the SAME query mid-write-storm: snapshot + buffered stream must cover
     every doc for each. Delivery is asynchronous under contention (a write may return before its
     event is delivered — the active drainer carries it), so each subscriber WAITS for its view to
     converge rather than assuming synchronous delivery; the bound turns a genuine loss into a fail. *)
  let counts =
    List.init 3 (fun _ ->
        Domain.spawn (fun () ->
            let seen = Hashtbl.create 256 in
            let h =
              Mini.run_publication "storm_p" ~user_id:None ~params:[]
                ~on:(function
                  | Added { id; _ } -> Hashtbl.replace seen id ()
                  | _ -> ())
            in
            while Atomic.get writing do
              Domain.cpu_relax ()
            done;
            let spins = ref 0 in
            while Hashtbl.length seen < 120 && !spins < 50_000_000 do
              incr spins;
              Domain.cpu_relax ()
            done;
            h.stop ();
            Hashtbl.length seen))
  in
  let seen_counts = List.map Domain.join counts in
  Domain.join writer;
  List.for_all (fun n -> n = 120) seen_counts

let%test "ordered observe: moved_to carries from/to indexes and changed_at the current index" =
  let c = coll "ord_obs" in
  let _ = Mini.Collection.insert c (doc [ ("_id", Bson.str "x"); ("r", Bson.int 1) ]) in
  let _ = Mini.Collection.insert c (doc [ ("_id", Bson.str "y"); ("r", Bson.int 2) ]) in
  let _ = Mini.Collection.insert c (doc [ ("_id", Bson.str "z"); ("r", Bson.int 3) ]) in
  let moved = ref None and chg_at = ref (-1) in
  let h =
    Mini.Collection.observe (Mini.Collection.find c ~sort:(doc [ ("r", Bson.int 1) ]) ())
      ~moved_to:(fun _ from to_ _ -> moved := Some (from, to_))
      ~changed_at:(fun _ _ idx -> chg_at := idx)
      ()
  in
  (* z's sort key drops to the front: order x,y,z → z,x,y — z moves index 2 → 0 *)
  ignore (Mini.Collection.update c (doc [ ("_id", Bson.str "z") ]) (doc [ ("$set", doc [ ("r", Bson.int 0) ]) ]));
  h.stop ();
  !moved = Some (2, 0) && !chg_at = 0

let%test "observe tells what becomes of the documents in its window, and fetches nothing for it" =
  let module Unread = struct
    include Burrow_core.Memory
    let find _ _ = failwith "fetched"
  end in
  let module R = Make (Unread) in
  let module C = R.Collection in
  let c = C.create ~transform:(fun d -> Bson.doc [ ("name", Option.value (Bson.get d "_id") ~default:Bson.Null); ("n", Option.value (Bson.get d "n") ~default:Bson.Null) ]) (Minimongo.create ()) in
  let put id n = ignore (C.update c ~upsert:true (doc [ ("_id", Bson.str id) ]) (doc [ ("$set", doc [ ("n", Bson.int n) ]) ])) in
  List.iter2 put [ "a"; "b"; "c" ] [ 1; 2; 3 ];
  let told = ref [] in
  let say what d = told := (what, Bson.get_string d "name", Bson.get_int d "n") :: !told in
  let h =
    C.observe (C.find c ~sort:(doc [ ("n", Bson.int 1) ]) ~limit:2 ())
      ~added:(say "added") ~changed:(fun d was -> say "was" was; say "is" d) ~removed:(say "removed") ()
  in
  put "a" 0; put "c" (-1);
  h.stop ();
  put "a" 7;
  let a n what = (what, Some "a", Some n) and b what = (what, Some "b", Some 2) in
  let first, later = List.partition (fun (what, _, _) -> what = "added") (List.rev !told) in
  first = [ a 1 "added"; b "added"; ("added", Some "c", Some (-1)) ] && later = [ a 1 "was"; a 0 "is"; b "removed" ]

let%test "ordered observe reads its window once to begin and once for each write, and hands out what the transform makes" =
  let finds = ref 0 in
  let module Counted = struct
    include Burrow_core.Memory
    let find c q = incr finds; find c q
  end in
  let module R = Make (Counted) in
  let module C = R.Collection in
  let named d = match Bson.get_string d "_id" with Some id -> Bson.doc [ ("name", Bson.str ("den " ^ id)) ] | None -> d in
  let c = C.create ~transform:named (Minimongo.create ()) in
  let add id = ignore (C.insert c (doc [ ("_id", Bson.str id) ])) in
  List.iter add [ "a"; "c"; "d" ];
  let told = ref [] and changed = ref 0 in
  let h =
    C.observe (C.find c ~sort:(doc [ ("_id", Bson.int 1) ]) ()) ()
      ~added_at:(fun d at _ -> told := (Bson.get_string d "name", at) :: !told; if at = 0 then add "b")
      ~changed_at:(fun _ _ _ -> incr changed)
  in
  let begun = !finds in
  add "e";
  ignore (C.update c ~multi:true (doc []) (doc [ ("$set", doc [ ("n", Bson.int 1) ]) ]));
  h.stop ();
  List.rev !told = [ (Some "den a", 0); (Some "den c", 1); (Some "den d", 2); (Some "den b", 1); (Some "den e", 4) ]
  && !changed = 5 && begun = 2 && !finds = 4

let%test "publication: a sorted+limited cursor maintains its top-N over the wire (window, not a leak)" =
  let c = coll "win_pub" in
  let add id s = ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str id); ("score", Bson.int s) ])) in
  add "a" 30; add "b" 20; add "k" 10;
  Mini.publish "win_p" (fun _ -> Mini.Cursor (Mini.Collection.find c ~sort:(doc [ ("score", Bson.int (-1)) ]) ~limit:2 ()));
  let live = Hashtbl.create 8 in
  let s =
    Mini.run_publication "win_p" ~user_id:None ~params:[]
      ~on:(function
        | Added { id; _ } -> Hashtbl.replace live id ()
        | Removed { id; _ } -> Hashtbl.remove live id
        | _ -> ())
  in
  (* initial top-2 *)
  let init_ok = Hashtbl.mem live "a" && Hashtbl.mem live "b" && Hashtbl.length live = 2 in
  (* a better-ranked doc displaces the boundary doc on the live wire *)
  add "d" 40;
  let windowed = Hashtbl.mem live "d" && Hashtbl.mem live "a" && (not (Hashtbl.mem live "b")) && Hashtbl.length live = 2 in
  s.stop ();
  init_ok && windowed

let%test "a part of a list comes with how many there are in all, and with each other number" =
  let c = coll "total_pub" in
  let add id room = ignore (Mini.Collection.insert c (doc [ ("_id", Bson.str id); ("room", Bson.str room) ])) in
  List.iter (fun id -> add id "den") [ "a"; "b"; "c" ];
  Mini.publish "total_p" (fun _ -> Mini.With_total ("total_p|", Mini.Collection.find c ~selector:(doc [ ("room", Bson.str "den") ]) ~limit:2 ()));
  let told = ref [] and shown = ref 0 in
  let on = function
    | (Added { collection; fields; _ } | Changed { collection; fields; _ }) when collection = Publication.totals ->
        told := Publication.total_of (Bson.Document fields) :: !told
    | Added _ -> incr shown
    | _ -> ()
  in
  let live = Mini.run_publication "total_p" ~user_id:None ~params:[] ~on in
  add "d" "den"; add "e" "burrow";
  ignore (Mini.Collection.remove c (doc [ ("_id", Bson.str "d") ]));
  live.stop ();
  add "f" "den";
  !shown = 2 && List.rev !told = [ 3; 4; 3 ]

let%test "a publication of nothing sends nothing" =
  Mini.publish "empty_p" (fun _ -> Mini.Cursors []);
  let docs, live = client "empty_p" in
  live.stop ();
  ids docs = []
