(* Engine — the public Burrow API: open/close lifecycle, the catalog, and the document operations.
   Reads run on immutable MVCC snapshots, lock-free. Writes go through a SINGLE group-committing writer
   fiber: submitters enqueue a job and await; the writer drains all queued jobs, runs each in an LMDB
   child transaction (per-write failure isolation), and commits the parent ONCE — so one ~8 ms
   F_FULLFSYNC is amortized across the whole batch (≈125 → 100k+ durable writes/s under load). DDL
   (catalog/index/validator) takes the same write lock the writer holds, so no two write transactions
   ever overlap. The {!Fennec_mongo_backend.S} adapter wrapping this lives in [mongo/dynamic/]. *)

module Store = Burrow_store.Store
module B = Bson

(* a submitted write: [body] runs in a child txn; [reply] resolves the submitter's promise; [coll] is
   notified to observers after the batch commits. The result type is existential (erased per job). *)
type job = Job : { body : [ `W ] Store.txn -> 'a; reply : ('a, exn) result -> unit; coll : string } -> job
type qitem = Do of job | Quit

type t = {
  store : Store.t;
  cat : Catalog.t;
  oplog : Oplog.t; (* the engine-wide change log — every committed write appends to it, in the same txn *)
  query_limit : int option; (* governance: max documents a read may materialize before Result_too_large *)
  mutable txn_held_since : float option; (* wall-clock when a workflow txn took the write lock — held-too-long observable *)
  observers : Observe.t;
  write_lock : Eio.Mutex.t; (* held during any write txn (the writer's batch OR a DDL Store.write) *)
  queue : qitem Eio.Stream.t;
  writer_done : unit Eio.Promise.t;
  writer_done_u : unit Eio.Promise.u;
}

type collection = Catalog.collection

(* DDL path: plain lock/unlock (not [Mutex.use_rw], which poisons on any exception — an expected write
   failure leaves the store consistent, so we just release + re-raise). *)
let with_write t f =
  Eio.Mutex.lock t.write_lock;
  Fun.protect ~finally:(fun () -> Eio.Mutex.unlock t.write_lock) f

(* Run a batch in ONE parent txn — each job in its own child (commit on success, abort on failure, so a
   Duplicate_key/Validation_failed in one job can't sink the batch), then commit the parent once. A
   later job sees earlier ones' changes (children merge into the parent), so intra-batch semantics match
   sequential writes. Observers are notified once per affected collection AFTER the durable commit and
   BEFORE replies resolve, so a caller's fence sees its deltas delivered by the time its write returns. *)
let process_batch t (jobs : job list) =
  Eio.Mutex.lock t.write_lock;
  let outcome =
    try
      let parent = Store.begin_write t.store in
      match jobs with
      | [ Job { body; reply; coll } ] ->
        (* fast path: a single write has no siblings to isolate from, so run it directly in the parent
           (no child txn). On failure abort the whole (single-job) txn. *)
        (match body parent with
         | v -> (
           match Store.commit_durable t.store parent with
           | () -> `One ((fun () -> reply (Ok v)), Some coll)
           | exception e -> `One ((fun () -> reply (Error e)), None))
         | exception e -> Store.abort parent; `One ((fun () -> reply (Error e)), None))
      | _ ->
        (* batch: each job in its own child txn for failure isolation; parent committed once *)
        let run (Job { body; reply; coll = _ }) =
          let ch = Store.child parent in
          let r = match body ch with v -> (match Store.commit_child ch with () -> Ok v | exception e -> Error e) | exception e -> (Store.abort ch; Error e) in
          fun pe -> reply (match (r, pe) with Ok v, None -> Ok v | Ok _, Some e -> Error e | Error e, _ -> Error e)
        in
        let deferred = List.map run jobs in
        let parent_err = match Store.commit_durable t.store parent with () -> None | exception e -> Some e in
        `Many (parent_err, deferred)
    with fatal -> `Fatal fatal
  in
  Eio.Mutex.unlock t.write_lock;
  match outcome with
  | `One (thunk, coll_opt) ->
    (match coll_opt with Some coll -> Observe.notify t.observers ~coll | None -> ());
    thunk ()
  | `Many (parent_err, deferred) ->
    (if parent_err = None then
       List.sort_uniq String.compare (List.map (fun (Job { coll; _ }) -> coll) jobs)
       |> List.iter (fun coll -> Observe.notify t.observers ~coll));
    List.iter (fun f -> f parent_err) deferred
  | `Fatal fatal -> List.iter (fun (Job { reply; _ }) -> reply (Error fatal)) jobs

(* the writer fiber: block for the first job, drain everything else queued right now into one batch *)
let rec writer_loop t =
  let first = Eio.Stream.take t.queue in
  let rec drain jobs quit =
    match Eio.Stream.take_nonblocking t.queue with
    | Some (Do j) -> drain (j :: jobs) quit
    | Some Quit -> drain jobs true
    | None -> (List.rev jobs, quit)
  in
  let jobs, quit = match first with Do j -> drain [ j ] false | Quit -> ([], true) in
  if jobs <> [] then process_batch t jobs;
  if quit then Eio.Promise.resolve t.writer_done_u () else writer_loop t

let open_ ~sw ?(durability = Store.Full) ?(map_size_gb = 128) ?query_limit ?oplog_keep path =
  let store = Store.open_ ~map_size_gb ~max_dbs:1024 ~durability path in
  let writer_done, writer_done_u = Eio.Promise.create () in
  let t =
    { store; cat = Catalog.open_ store; oplog = Oplog.make ?keep:oplog_keep store; query_limit;
      txn_held_since = None; observers = Observe.create (); write_lock = Eio.Mutex.create ();
      queue = Eio.Stream.create 4096; writer_done; writer_done_u }
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> writer_loop t; `Stop_daemon);
  t

(* enqueue a write and await its durable result (re-raising the body's exception on failure) *)
let submit t ~coll body =
  let p, r = Eio.Promise.create () in
  Eio.Stream.add t.queue (Do (Job { body; reply = Eio.Promise.resolve r; coll }));
  match Eio.Promise.await p with Ok v -> v | Error e -> raise e

let close t =
  Eio.Stream.add t.queue Quit;
  Eio.Promise.await t.writer_done;
  Store.close t.store

let store t = t.store

(* Online hot backup (see the .mli): the storage facade copies a consistent snapshot off the write path,
   so writers keep running. Restore = open the resulting directory as a database. *)
let backup t ~dir ?compact () = Store.backup t.store ~dir ?compact ()
let usage t = Store.usage t.store

(* how long the current workflow transaction has held the global write lock (None when idle) — see the
   .mli; a long hold stalls all writes, so observability/a watchdog polls this to alarm. *)
let transaction_held_for t =
  match t.txn_held_since with None -> None | Some since -> Some (Unix.gettimeofday () -. since)

(* the change log (see the .mli): consumers — change streams / PITR / replication — tail it from an LSN *)
let oplog_lsn t = Oplog.current_lsn t.oplog
let oplog_floor t = Store.read t.store (fun txn -> Oplog.oldest_lsn t.oplog txn)
let oplog_tail t ~from_lsn ~limit = Store.read t.store (fun txn -> Oplog.tail t.oplog txn ~from_lsn ~limit)

(* An EXISTING collection resolves without the write lock (the catalog cache is lock-free): a workflow's
   open transaction holds that lock, so a lookup inside it — the outbox resolving its collection per
   enqueue, a workflow's second collection — would otherwise wait on itself forever. Only CREATING a
   collection is DDL; it re-checks under the lock (another fiber may have just created it). *)
let collection t name =
  match Catalog.collection_opt t.cat name with
  | Some c -> c
  | None -> with_write t (fun () -> Catalog.collection t.cat name)
let collection_opt t name = Catalog.collection_opt t.cat name
let collection_names t = List.map (fun (c : Catalog.collection) -> c.Catalog.name) (Catalog.collections t.cat)

(* ---- ids ---------------------------------------------------------------------------------- *)

let id_to_string = function B.Object_id h -> h | B.String s -> s | other -> B.to_string other

(* the inserted document with an [_id] guaranteed (generated as an ObjectId when absent, matching the
   mongod path Burrow replaces); returns the id value and the (possibly extended) document *)
let ensure_id (doc : B.t) : B.t * B.t =
  match doc with
  | B.Document fields -> (
    match List.assoc_opt "_id" fields with
    | Some id -> (id, doc)
    | None ->
      let id = B.Object_id (Query.Id.object_id ()) in
      (id, B.Document (("_id", id) :: fields)))
  | _ -> invalid_arg "Burrow: insert expects a Document"

(* ---- writes (through the group-committing writer fiber) ----------------------------------- *)

let insert t (c : collection) doc =
  let id, doc = ensure_id doc in
  submit t ~coll:c.name (fun txn ->
      Write.insert txn c doc;
      Oplog.append t.oplog txn ~op:Oplog.Insert ~ns:c.name ~id ~doc:(Some doc));
  id_to_string id

let update t (c : collection) ~multi ~upsert selector modifier =
  submit t ~coll:c.name (fun txn ->
      let affected = Write.update txn c ~multi ~upsert selector modifier in
      List.iter
        (fun (id, new_doc) -> Oplog.append t.oplog txn ~op:Oplog.Update ~ns:c.name ~id ~doc:(Some new_doc))
        affected;
      List.length affected)

let remove t (c : collection) selector =
  submit t ~coll:c.name (fun txn ->
      let ids = Write.remove txn c selector in
      List.iter (fun id -> Oplog.append t.oplog txn ~op:Oplog.Delete ~ns:c.name ~id ~doc:None) ids;
      List.length ids)

(* ---- reads -------------------------------------------------------------------------------- *)

(* only the path that reads everything looks here *)
let on_scan : (string -> selector:B.t -> unit) ref = ref (fun _ ~selector:_ -> ())

let plan_for (c : collection) ~selector ~sort =
  match Planner.plan c.indexes ~selector ~sort with
  | Plan.Collection_scan as plan -> if selector <> B.Document [] then !on_scan c.name ~selector; plan
  | plan -> plan

let find t (c : collection) ~selector ~sort ~skip ~limit ~fields =
  Store.read t.store (fun txn ->
      let plan = plan_for c ~selector ~sort in
      Executor.find ?cap:t.query_limit txn c plan ~selector ~sort ~skip ~limit ~fields)

let find_one t (c : collection) ~selector ~sort ~skip ~fields =
  Store.read t.store (fun txn ->
      let plan = plan_for c ~selector ~sort in
      Executor.find_one ?cap:t.query_limit txn c plan ~selector ~sort ~skip ~fields)

let count t (c : collection) ~selector =
  Store.read t.store (fun txn ->
      let plan = plan_for c ~selector ~sort:(B.Document []) in
      Executor.count txn c plan ~selector)

(* Describe the access path the planner would choose for the query WITHOUT executing it — the winningPlan
   doc (Mongo queryPlanner shape): stage + indexName + direction. For diagnostics / the [explain] command. *)
let explain _t (c : collection) ~selector ~sort : B.t =
  let ixscan index reverse =
    B.Document
      [ ("stage", B.String "IXSCAN"); ("indexName", B.String index);
        ("direction", B.String (if reverse then "backward" else "forward")) ]
  in
  match Planner.plan c.indexes ~selector ~sort with
  | Plan.Id_point _ -> B.Document [ ("stage", B.String "IDHACK") ]
  | Plan.Collection_scan -> B.Document [ ("stage", B.String "COLLSCAN"); ("direction", B.String "forward") ]
  | Plan.Index_scan { index; reverse; _ } -> ixscan index reverse
  | Plan.Index_union pairs ->
    B.Document [ ("stage", B.String "OR"); ("inputStages", B.Array (List.map (fun (i, _) -> ixscan i false) pairs)) ]
  | Plan.Index_intersect pairs ->
    B.Document [ ("stage", B.String "AND_SORTED"); ("inputStages", B.Array (List.map (fun (i, _) -> ixscan i false) pairs)) ]

(* distinct values of [key] (dotted path) across documents matching [selector]; array values are
   unwrapped and the result deduped by the total Bson order *)
let distinct t (c : collection) ~key ~selector =
  let docs =
    Store.read t.store (fun txn ->
        let plan = plan_for c ~selector ~sort:(B.Document []) in
        Executor.matched ?cap:t.query_limit txn c plan ~selector)
  in
  List.sort_uniq B.compare
    (List.concat_map
       (fun d -> match Query.Matcher.get_path d key with None -> [] | Some (B.Array els) -> els | Some v -> [ v ])
       docs)

(* one-shot aggregation pipeline over the collection's documents (reuses the pure pipeline engine);
   [lookup] resolves a foreign collection for $lookup / $unionWith *)
let aggregate t (c : collection) ?(lookup = fun _ -> []) pipeline =
  let docs =
    Store.read t.store (fun txn ->
        let acc = ref [] in
        Record.iter txn c.records (fun ~id_key:_ ~doc -> acc := doc :: !acc; true);
        List.rev !acc)
  in
  (match t.query_limit with
   | Some n when List.compare_length_with docs n > 0 -> raise (Executor.Result_too_large n)
   | _ -> ());
  Query.Aggregate.run ~lookup pipeline docs

(* ---- workflow transactions (the native-rollback backend for [Fennec_mongo_dynamic.Tx]) -----------
   A workflow must commit or roll back ATOMICALLY. [begin_txn] takes the single write lock and opens ONE
   parent LMDB txn for the whole workflow; the workflow's reads and writes route through it (the [*_in]
   ops — and because an LMDB write txn reads its own pending writes, read-your-writes is free, matching
   the in-memory backend). [commit_txn] commits the parent ONCE (one fsync) then reveals the deltas to
   observers; [abort_txn] discards them (observers never saw the pending intermediate states, so there is
   nothing to un-notify). The group-committing writer fiber and DDL block on the SAME write lock for the
   workflow's duration — exactly the single-writer serialization LMDB requires and the in-memory
   transaction already imposes. The non-transactional path (submit / the writer) is completely untouched.
   (Holding the lock across an in-workflow external call serializes other writes for that span; shortening
   the held txn around the cliff is the §7 follow-on, not needed for correctness.) *)
type session = { sparent : [ `W ] Store.txn; mutable stouched : string list; soplog : Oplog.t }

let begin_txn t : session =
  Eio.Mutex.lock t.write_lock;
  t.txn_held_since <- Some (Unix.gettimeofday ());
  { sparent = Store.begin_write t.store; stouched = []; soplog = t.oplog }

let commit_txn t (s : session) : unit =
  Fun.protect ~finally:(fun () -> t.txn_held_since <- None; Eio.Mutex.unlock t.write_lock) (fun () ->
      Store.commit_durable t.store s.sparent);
  (* committed + durable: reveal each touched collection's new state to observers, once *)
  List.sort_uniq String.compare s.stouched |> List.iter (fun coll -> Observe.notify t.observers ~coll)

let abort_txn t (s : session) : unit =
  Fun.protect ~finally:(fun () -> t.txn_held_since <- None; Eio.Mutex.unlock t.write_lock) (fun () -> Store.abort s.sparent)

let touched_in (s : session) (c : collection) = s.stouched <- c.name :: s.stouched

let insert_in (s : session) (c : collection) doc =
  let id, doc = ensure_id doc in
  Write.insert s.sparent c doc;
  Oplog.append s.soplog s.sparent ~op:Oplog.Insert ~ns:c.name ~id ~doc:(Some doc);
  touched_in s c;
  id_to_string id

let update_in (s : session) (c : collection) ~multi ~upsert selector modifier =
  let affected = Write.update s.sparent c ~multi ~upsert selector modifier in
  List.iter
    (fun (id, new_doc) -> Oplog.append s.soplog s.sparent ~op:Oplog.Update ~ns:c.name ~id ~doc:(Some new_doc))
    affected;
  touched_in s c;
  List.length affected

let remove_in (s : session) (c : collection) selector =
  let ids = Write.remove s.sparent c selector in
  List.iter (fun id -> Oplog.append s.soplog s.sparent ~op:Oplog.Delete ~ns:c.name ~id ~doc:None) ids;
  touched_in s c;
  List.length ids

let find_in (s : session) (c : collection) ~selector ~sort ~skip ~limit ~fields =
  let plan = plan_for c ~selector ~sort in
  Executor.find s.sparent c plan ~selector ~sort ~skip ~limit ~fields

let find_one_in (s : session) (c : collection) ~selector ~sort ~skip ~fields =
  let plan = plan_for c ~selector ~sort in
  Executor.find_one s.sparent c plan ~selector ~sort ~skip ~fields

let count_in (s : session) (c : collection) ~selector =
  let plan = plan_for c ~selector ~sort:(B.Document []) in
  Executor.count s.sparent c plan ~selector

let distinct_in (s : session) (c : collection) ~key ~selector =
  let docs =
    let plan = plan_for c ~selector ~sort:(B.Document []) in
    Executor.matched s.sparent c plan ~selector
  in
  List.sort_uniq B.compare
    (List.concat_map
       (fun d -> match Query.Matcher.get_path d key with None -> [] | Some (B.Array els) -> els | Some v -> [ v ])
       docs)

let aggregate_in (s : session) (c : collection) ?(lookup = fun _ -> []) pipeline =
  let docs =
    let acc = ref [] in
    Record.iter s.sparent c.records (fun ~id_key:_ ~doc -> acc := doc :: !acc; true);
    List.rev !acc
  in
  Query.Aggregate.run ~lookup pipeline docs

(* ---- live observation (observeChanges) ---------------------------------------------------- *)

let strip_id = function
  | B.Document fs -> B.Document (List.filter (fun (k, _) -> k <> "_id") fs)
  | d -> d

(* Register a live observer over the query. The recompute closure re-runs the query (membership via a
   full recompute, so sort/skip/limit are honored), keying by the document's [_id] and emitting the
   projected fields with [_id] stripped. Returns the unregister function. *)
let observe_changes t (c : collection) ~selector ~sort ~skip ~limit ~fields ~added ~changed ~removed =
  let proj = if fields = B.Document [] then None else Some (Query.Projection.of_fields fields) in
  let recompute () =
    Store.read t.store (fun txn ->
        let plan = plan_for c ~selector ~sort in
        let docs = Executor.find txn c plan ~selector ~sort ~skip ~limit ~fields:(B.Document []) in
        List.map
          (fun d ->
            let id = id_to_string (Option.value ~default:B.Null (B.get d "_id")) in
            let f = match proj with None -> d | Some p -> Query.Projection.apply p d in
            (id, strip_id f))
          docs)
  in
  Observe.add t.observers ~coll:c.name ~recompute ~added ~changed ~removed

(* Notification is synchronous within each write, so by the time a write returns its deltas are
   delivered; the fence runs immediately. *)
let fence _t (_c : collection) k = k ()

(* ---- index / validator DDL ---------------------------------------------------------------- *)

(* an online backfill submits this many records per chunk through the writer, so live writes interleave *)
let online_index_chunk = 1000

(* DDL descriptors carried in a Command oplog entry, so a replica replays the schema change (index build /
   drop), not just document writes — keeping its query plans in parity with the source. *)
let ddl_create_index ~name ~keys ~unique ~sparse =
  B.Document
    [ ("ddl", B.String "createIndex"); ("name", B.String name); ("keys", keys); ("unique", B.Bool unique);
      ("sparse", B.Bool sparse) ]

let ddl_drop_index ~name = B.Document [ ("ddl", B.String "dropIndex"); ("name", B.String name) ]
let ddl_drop_collection () = B.Document [ ("ddl", B.String "dropCollection") ]

let ddl_set_validator v =
  B.Document (("ddl", B.String "setValidator") :: (match v with Some s -> [ ("validator", s) ] | None -> []))

(* the index build WITHOUT logging — shared by the public [ensure_index] and oplog replay. Returns whether
   it actually created the index (idempotent: an existing name is a no-op returning [false]). *)
let ensure_index_core t (c : collection) ~name ~keys ~unique ~sparse =
  (* an index that already exists is a lock-free no-op (boot-time reconciliation re-ensures every declared
     index, and may do so inside a workflow's transaction) — the paths below re-check under the lock *)
  if List.mem name (Catalog.index_names c) then false
  else if unique then
    (* unique: build SYNCHRONOUSLY under the write lock. A partial unique index can't validate concurrent
       writes (a not-yet-backfilled row's conflict would be missed), so it isn't exposed until fully
       built — the whole backfill runs in one held transaction. *)
    with_write t (fun () ->
        match Catalog.ensure_index t.cat c ~name ~keys ~unique ~sparse ~ready:true with
        | None -> false
        | Some idx -> Store.write t.store (fun txn -> Write.backfill_index txn c idx); true)
  else begin
    (* non-unique: build ONLINE. Phase 1 — register [ready=false]: the planner skips it (a query never
       sees partial results) while new writes still maintain it (it's in [c.indexes]). Phase 2 — backfill
       existing records in chunks SUBMITTED THROUGH THE WRITER, so other writes interleave between chunks
       (no long lock). Phase 3 — flip it ready. A crash mid-build leaves [ready=false] on disk, which
       {!Catalog.open_} drops on reopen. *)
    match with_write t (fun () -> Catalog.ensure_index t.cat c ~name ~keys ~unique ~sparse ~ready:false) with
    | None -> false
    | Some idx ->
      let rec backfill from =
        let n, last = submit t ~coll:c.name (fun txn -> Write.backfill_chunk txn c idx ~from ~limit:online_index_chunk) in
        if n >= online_index_chunk then backfill last
      in
      backfill None;
      with_write t (fun () -> Catalog.set_index_ready t.cat c idx);
      true
  end

let ensure_index t (c : collection) ~name ~keys ~unique ~sparse =
  (* log the DDL only when an index was actually created, so a repeated ensure at startup isn't re-logged *)
  if ensure_index_core t c ~name ~keys ~unique ~sparse then
    submit t ~coll:c.name (fun txn ->
        Oplog.append t.oplog txn ~op:Oplog.Command ~ns:c.name ~id:B.Null
          ~doc:(Some (ddl_create_index ~name ~keys ~unique ~sparse)))

(* the index drop WITHOUT logging. Returns whether the index existed (so the public op logs only real drops). *)
let drop_index_core t (c : collection) ~name =
  let existed = List.mem name (Catalog.index_names c) in
  with_write t (fun () -> Catalog.drop_index t.cat c ~name);
  existed

let drop_index t (c : collection) ~name =
  if drop_index_core t c ~name then
    submit t ~coll:c.name (fun txn ->
        Oplog.append t.oplog txn ~op:Oplog.Command ~ns:c.name ~id:B.Null ~doc:(Some (ddl_drop_index ~name)))

(* drop a whole collection (not just empty it): removes its records, indexes, validator, and catalog entry.
   Logs a Command only when the collection existed, so a repeated drop isn't re-logged. *)
let drop_collection t name =
  if with_write t (fun () -> Catalog.drop_collection t.cat name) then
    submit t ~coll:name (fun txn ->
        Oplog.append t.oplog txn ~op:Oplog.Command ~ns:name ~id:B.Null ~doc:(Some (ddl_drop_collection ())))
let index_names (c : collection) = Catalog.index_names c

let index_specs (c : collection) =
  List.map (fun (i : Catalog.index) -> (i.Catalog.iname, i.Catalog.keys, i.Catalog.unique)) c.Catalog.indexes
let validator (c : collection) = Catalog.validator c

(* an unchanged validator is a lock-free no-op — no write, and no oplog entry (boot-time reconciliation
   installs every declared validator on every start, which must neither re-log the DDL nor wait on a
   workflow's held write lock) *)
let set_validator t (c : collection) v =
  if Option.equal Bson.equal (Catalog.validator c) v then ()
  else begin
  with_write t (fun () -> Catalog.set_validator t.cat c v);
  submit t ~coll:c.name (fun txn ->
      Oplog.append t.oplog txn ~op:Oplog.Command ~ns:c.name ~id:B.Null ~doc:(Some (ddl_set_validator v)))
  end

(* replay a DDL command entry on a replica: re-run the schema change via the NON-logging cores *)
let apply_ddl t ~ns d =
  match B.get_string d "ddl" with
  | Some "createIndex" ->
    ignore
      (ensure_index_core t (collection t ns)
         ~name:(Option.value ~default:"" (B.get_string d "name"))
         ~keys:(Option.value ~default:(B.Document []) (B.get d "keys"))
         ~unique:(Option.value ~default:false (B.get_bool d "unique"))
         ~sparse:(Option.value ~default:false (B.get_bool d "sparse")))
  | Some "dropIndex" -> ignore (drop_index_core t (collection t ns) ~name:(Option.value ~default:"" (B.get_string d "name")))
  | Some "dropCollection" -> ignore (with_write t (fun () -> Catalog.drop_collection t.cat ns))
  | Some "setValidator" ->
    (* resolve the collection OUTSIDE the write lock — [collection] itself takes it, and the mutex is not
       reentrant (nesting it deadlocks) *)
    let c = collection t ns in
    with_write t (fun () -> Catalog.set_validator t.cat c (B.get d "validator"))
  | _ -> ()

(* apply one change-log entry idempotently to THIS engine — a data OR schema change, NOT re-appended to the
   oplog (replay must not re-log). Routes CRUD through the writer for the single-writer invariant; a Command
   replays the DDL via {!apply_ddl}. The PITR-replay / replica-follower path. *)
let oplog_apply t (e : Oplog.entry) =
  match e.Oplog.op with
  | Oplog.Command -> ( match e.Oplog.doc with Some d -> apply_ddl t ~ns:e.Oplog.ns d | None -> ())
  | _ ->
    let c = collection t e.Oplog.ns in
    submit t ~coll:c.name (fun txn ->
        match (e.Oplog.op, e.Oplog.doc) with
        | (Oplog.Insert | Oplog.Update), Some d -> Write.replace_by_id txn c ~id:e.Oplog.id d
        | Oplog.Delete, _ -> Write.remove_by_id txn c ~id:e.Oplog.id
        | _ -> ())
