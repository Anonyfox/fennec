module Store = Burrow_store.Store
module Bin = Burrow_binary
module B = Bson

type index = {
  iname : string;
  keys : (string * int) list;
  unique : bool;
  sparse : bool; (* a sparse index skips a document that omits ALL its key fields (MongoDB sparse) *)
  mutable multikey : bool; (* set once any document indexes an array field — gates sort-via-index *)
  mutable ready : bool; (* false while an online build backfills it — the planner skips a non-ready index *)
  db : Store.db;
}

type collection = {
  name : string;
  records : Record.t;
  meta : Store.db; (* the shared metadata sub-DB, so writes can persist index flags in their txn *)
  mutable indexes : index list;
  mutable validator : B.t option;
}

module Names = Map.Make (String)

(* The collection cache is read LOCK-FREE and replaced copy-on-write. Lookups of an existing collection
   run on any domain and must never wait on the engine's write lock — a workflow's open transaction holds
   that lock for its whole duration, and a lookup inside the workflow would wait on itself. DDL (the only
   writer) is serialized by the engine under that lock, so get-then-set below never races another writer;
   an [Atomic] publishes each new map safely to every domain. *)
type t = { store : Store.t; meta : Store.db; colls : collection Names.t Atomic.t }

let find t name = Names.find_opt name (Atomic.get t.colls)
let publish t name c = Atomic.set t.colls (Names.add name c (Atomic.get t.colls))
let forget t name = Atomic.set t.colls (Names.remove name (Atomic.get t.colls))

let store t = t.store

(* meta-db key layout: a 1-char tag, NUL, then NUL-separated names. These are KEYS (length-delimited
   MDB_vals), so embedded NULs are fine. *)
let ckey name = "c\000" ^ name
let ikey coll iname = "i\000" ^ coll ^ "\000" ^ iname
let vkey coll = "v\000" ^ coll

(* Sub-DB NAMES, by contrast, are passed to mdb_dbi_open as C strings (NUL-terminated), so they MUST
   be NUL-free or they'd truncate and collide (every "idx\000..." -> "idx"). Length-prefix the
   collection so the (coll, iname) split is unambiguous regardless of separator characters. *)
let rec_db_name coll = "rec:" ^ coll
let idx_db_name coll iname = Printf.sprintf "idx:%d:%s:%s" (String.length coll) coll iname

let parse_keys : B.t -> (string * int) list = function
  | B.Document kvs ->
    List.map
      (fun (f, v) ->
        ( f,
          match v with
          | B.Int n -> n
          | B.Int64 n -> Int64.to_int n
          | B.Float x -> int_of_float x
          | _ -> 1 ))
      kvs
  | _ -> []

let keys_doc (keys : (string * int) list) : B.t = B.Document (List.map (fun (f, d) -> (f, B.Int d)) keys)

let index_spec_doc keys unique sparse multikey ready =
  B.Document
    [ ("keys", keys_doc keys); ("unique", B.Bool unique); ("sparse", B.Bool sparse);
      ("multikey", B.Bool multikey); ("ready", B.Bool ready) ]

let persist_index txn (c : collection) (idx : index) =
  Store.put txn c.meta (ikey c.name idx.iname)
    (Bin.encode (index_spec_doc idx.keys idx.unique idx.sparse idx.multikey idx.ready))

let open_ store =
  let meta = Store.db store "meta" in
  let t = { store; meta; colls = Atomic.make Names.empty } in
  (* phase 1: scan meta into plain data (read txn; no sub-DB opens inside it) *)
  let coll_names = ref [] and idx_entries = ref [] and validators = ref [] in
  Store.read store (fun txn ->
      Store.iter txn meta (fun ~key ~data ->
          let n = String.length key in
          if n >= 2 && key.[1] = '\000' then begin
            let rest = String.sub key 2 (n - 2) in
            match key.[0] with
            | 'c' -> coll_names := rest :: !coll_names
            | 'i' -> (
              match String.index_opt rest '\000' with
              | Some j ->
                let coll = String.sub rest 0 j
                and iname = String.sub rest (j + 1) (String.length rest - j - 1) in
                idx_entries := (coll, iname, data) :: !idx_entries
              | None -> ())
            | 'v' -> validators := (rest, data) :: !validators
            | _ -> ()
          end;
          true));
  (* phase 2: open record sub-DBs (outside the read txn) *)
  List.iter
    (fun name ->
      let records = Record.make (Store.db store (rec_db_name name)) in
      publish t name { name; records; meta; indexes = []; validator = None })
    !coll_names;
  (* phase 3: attach indexes. An index persisted [ready=false] was caught mid online-build by a crash —
     it's incomplete, so DROP it (clear its entries + forget it) rather than serve partial results; the
     caller re-creates it. A missing [ready] field (pre-online-build data) defaults to [true]. *)
  List.iter
    (fun (coll, iname, data) ->
      match find t coll with
      | None -> ()
      | Some c ->
        let spec = Bin.decode data in
        let kd = Option.value ~default:(B.Document []) (B.get spec "keys") in
        let unique = match B.get spec "unique" with Some (B.Bool b) -> b | _ -> false in
        let sparse = match B.get spec "sparse" with Some (B.Bool b) -> b | _ -> false in
        let multikey = match B.get spec "multikey" with Some (B.Bool b) -> b | _ -> false in
        let ready = match B.get spec "ready" with Some (B.Bool b) -> b | _ -> true in
        let db = Store.db store (idx_db_name coll iname) in
        if ready then c.indexes <- { iname; keys = parse_keys kd; unique; sparse; multikey; ready; db } :: c.indexes
        else
          Store.write store (fun txn ->
              ignore (Store.del txn c.meta (ikey coll iname));
              Store.clear txn db))
    !idx_entries;
  (* phase 4: validators *)
  List.iter
    (fun (coll, data) ->
      match find t coll with Some c -> c.validator <- Some (Bin.decode data) | None -> ())
    !validators;
  t

let collection_opt = find
let collections t = Names.fold (fun _ c acc -> c :: acc) (Atomic.get t.colls) []

let collection t name =
  match find t name with
  | Some c -> c
  | None ->
    let records = Record.make (Store.db t.store (rec_db_name name)) in
    Store.write t.store (fun txn -> Store.put txn t.meta (ckey name) "");
    let c = { name; records; meta = t.meta; indexes = []; validator = None } in
    publish t name c;
    c

let index_names c = List.map (fun i -> i.iname) c.indexes

let ensure_index t c ~name ~keys ~unique ~sparse ~ready =
  if List.exists (fun i -> i.iname = name) c.indexes then None
  else begin
    let parsed = parse_keys keys in
    let db = Store.db t.store (idx_db_name c.name name) in
    Store.write t.store (fun txn ->
        Store.put txn t.meta (ikey c.name name) (Bin.encode (index_spec_doc parsed unique sparse false ready)));
    let idx = { iname = name; keys = parsed; unique; sparse; multikey = false; ready; db } in
    c.indexes <- idx :: c.indexes;
    Some idx
  end

let drop_index t c ~name =
  match List.find_opt (fun i -> i.iname = name) c.indexes with
  | None -> ()
  | Some idx ->
    c.indexes <- List.filter (fun i -> i.iname <> name) c.indexes;
    Store.write t.store (fun txn ->
        ignore (Store.del txn t.meta (ikey c.name name));
        Store.clear txn idx.db)

(* drop a collection entirely: clear its record + index sub-DBs, remove ALL its metadata (each index, the
   validator, the collection entry), and forget the handle. Returns whether it existed. Idempotent. *)
let drop_collection t name =
  match find t name with
  | None -> false
  | Some c ->
    Store.write t.store (fun txn ->
        List.iter
          (fun (idx : index) -> ignore (Store.del txn t.meta (ikey name idx.iname)); Store.clear txn idx.db)
          c.indexes;
        Record.clear txn c.records;
        ignore (Store.del txn t.meta (vkey name));
        ignore (Store.del txn t.meta (ckey name)));
    forget t name;
    true

(* flip a freshly-backfilled online index to ready (query-visible) and persist the flag *)
let set_index_ready t c (idx : index) =
  idx.ready <- true;
  Store.write t.store (fun txn -> persist_index txn c idx)

let validator c = c.validator

let set_validator t c v =
  c.validator <- v;
  Store.write t.store (fun txn ->
      match v with
      | Some schema -> Store.put txn t.meta (vkey c.name) (Bin.encode schema)
      | None -> ignore (Store.del txn t.meta (vkey c.name)))
