(* The client-side merge store — Meteor's SessionDocumentView relocated to the client (DATAFLOW.md
   §5b). The server is stateless on the hot path: it forwards each subscription's observe delta
   TAGGED with the sub id, and the client does the merge here, where it is cheap and distributed
   (the client holds every visible doc in minimongo anyway).

   Per collection: one Minimongo store holding the WINNING (merged) documents. Per (collection, id):
   a [doc_view] with
     - exists_in : which subs currently include the doc (refcount for removal),
     - fields    : per field, a precedence list ordered by subscription precedence (earliest sub
                   wins; on clear/remove the next sub's value takes over).
   Each sub also remembers the set of (collection,id) it touched, so stopping a sub is O(that sub's
   docs). The collection carries a version + listeners so the Fur binding can recompute. Pure
   (bson + minimongo) → native AND JS.

   CONCURRENCY: in the browser the store is single-threaded; on the server one SSR-shared store may
   be touched by several domains' render fibers. One [t.lock] guards every read snapshot and every
   mutation; listener notification ("fires") ALWAYS happens after the lock is released — a listener
   may freely re-enter (Live's recompute calls [fetch]). Each public mutation is one atomic section
   whose touched collections fire exactly ONCE afterwards (the burst coalescing this also buys is
   what keeps a W-doc seed at O(W) instead of O(W²) re-snapshots). *)

module C = Minimongo

(* [gone]: a simulation has taken the field away, whoever else has a value for it; [value] says nothing then *)
type field_entry = { sub : string; prec : int; value : Bson.t; gone : bool }

type doc_view = {
  exists_in : (string, int) Hashtbl.t; (* subId -> precedence *)
  fields : (string, field_entry list) Hashtbl.t; (* field -> precedence list (asc by prec) *)
  (* sim subs currently HIDING this doc (an optimistic delete): while non-empty the doc is absent
     from the visible store but the view survives — dropping the sim restores it (precedence can't
     express absence, so hiding is its own axis) *)
  hidden_by : (string, unit) Hashtbl.t;
}

type collection_view = {
  store : C.t;
  docs : (string, doc_view) Hashtbl.t;
  listeners : (int, unit -> unit) Hashtbl.t;
  mutable lc : int;
  mutable version : int;
  (* ids in this collection are Object_id (a MONGO-idGeneration collection), so [recompute]
     reconstructs the typed [_id] — the DDP wire and the seed carry it as a hex string, but a MONGO
     collection's documents must keep [Bson.Object_id] so [find]/[$lookup] by [_id] match the server.
     Inferred from a seeded document's typed [_id]; a live-only MONGO collection (never seeded)
     defaults to string ids. *)
  mutable oid : bool;
  (* O(1) dirty-set membership within a mutation section — avoids an O(W) List.memq per touched view *)
  mutable in_dirty : bool;
}

type sub_info = {
  order : int; (* subscription precedence: lower = wins (distinct from field_entry.prec) *)
  contributed : (string, string * string) Hashtbl.t; (* key -> (collection,id) *)
}

type t = {
  lock : Mutex.t; (* guards everything below; never held across a listener fire *)
  collections : (string, collection_view) Hashtbl.t;
  subs : (string, sub_info) Hashtbl.t;
  (* per sub: docs it SEEDED (SSR) that the live snapshot hasn't re-confirmed yet — dropped on the
     sub's first [ready] (quiescence), so a doc deleted between SSR and the socket opening doesn't
     linger as a stale fast-render row *)
  tentative : (string, (string * string, unit) Hashtbl.t) Hashtbl.t;
  mutable seq : int;
  (* sim subs get precedences from a NEGATIVE, descending band: every simulation wins over every
     real subscription, and a later simulation wins over an earlier one (per field) *)
  mutable sim_seq : int;
  (* the collections a mutation section touched — their listeners fire (once each) after unlock *)
  mutable dirty : collection_view list;
}

let create () =
  { lock = Mutex.create (); collections = Hashtbl.create 8; subs = Hashtbl.create 16;
    tentative = Hashtbl.create 16; seq = 0; sim_seq = 0; dirty = [] }

let with_lock t f =
  Mutex.lock t.lock;
  match f () with
  | v ->
      Mutex.unlock t.lock;
      v
  | exception e ->
      Mutex.unlock t.lock;
      raise e

(* run a mutation as one atomic section, then fire each touched collection's listeners ONCE, outside
   the lock (so a listener can re-enter — Live's recompute calls [fetch]) *)
let mutate t f =
  let v, fired =
    with_lock t (fun () ->
        let v = f () in
        let d = t.dirty in
        t.dirty <- [];
        List.iter (fun cv -> cv.in_dirty <- false) d;
        (v, d))
  in
  List.iter (fun cv -> Hashtbl.iter (fun _ f -> f ()) cv.listeners) fired;
  v

(* ---- collections (internal: call under [t.lock]) -------------------------- *)

let ensure_collection t name : collection_view =
  match Hashtbl.find_opt t.collections name with
  | Some cv -> cv
  | None ->
      let cv =
        { store = C.plain (); docs = Hashtbl.create 64; listeners = Hashtbl.create 4; lc = 0; version = 0;
          oid = false; in_dirty = false }
      in
      Hashtbl.replace t.collections name cv;
      cv

(* bump the version + mark the view for the post-unlock notify (coalesced: once per section) *)
let bump t cv =
  cv.version <- cv.version + 1;
  if not cv.in_dirty then begin
    cv.in_dirty <- true;
    t.dirty <- cv :: t.dirty
  end

let store t name = with_lock t (fun () -> (ensure_collection t name).store)
let version t name = with_lock t (fun () -> match Hashtbl.find_opt t.collections name with Some cv -> cv.version | None -> 0)

let on_change t name f =
  with_lock t (fun () ->
      let cv = ensure_collection t name in
      cv.lc <- cv.lc + 1;
      let id = cv.lc in
      Hashtbl.replace cv.listeners id f;
      id)

let off_change t name id =
  with_lock t (fun () ->
      match Hashtbl.find_opt t.collections name with Some cv -> Hashtbl.remove cv.listeners id | None -> ())

(* ---- subscriptions registry (internal) ------------------------------------ *)

let ensure_sub t sub : sub_info =
  match Hashtbl.find_opt t.subs sub with
  | Some i -> i
  | None ->
      let i = { order = t.seq; contributed = Hashtbl.create 32 } in
      t.seq <- t.seq + 1;
      Hashtbl.replace t.subs sub i;
      i

let sub_prec t sub = match Hashtbl.find_opt t.subs sub with Some i -> i.order | None -> max_int

let track t sub collection id =
  match Hashtbl.find_opt t.subs sub with
  | Some i -> Hashtbl.replace i.contributed (collection ^ "\000" ^ id) (collection, id)
  | None -> ()

let untrack t sub collection id =
  match Hashtbl.find_opt t.subs sub with
  | Some i -> Hashtbl.remove i.contributed (collection ^ "\000" ^ id)
  | None -> ()

(* ---- field precedence (internal) ------------------------------------------ *)

let set_field ?(gone = false) dv field sub prec value =
  let cur = match Hashtbl.find_opt dv.fields field with Some l -> l | None -> [] in
  let without = List.filter (fun e -> e.sub <> sub) cur in
  let sorted = List.sort (fun a b -> compare a.prec b.prec) ({ sub; prec; value; gone } :: without) in
  Hashtbl.replace dv.fields field sorted

let clear_field dv field sub =
  match Hashtbl.find_opt dv.fields field with
  | None -> ()
  | Some cur -> (
      match List.filter (fun e -> e.sub <> sub) cur with
      | [] -> Hashtbl.remove dv.fields field
      | l -> Hashtbl.replace dv.fields field l)

let drop_sub_from_doc dv sub =
  Hashtbl.remove dv.exists_in sub;
  Hashtbl.remove dv.hidden_by sub;
  (* iterate over a snapshot of keys since clear_field mutates the table *)
  let fkeys = Hashtbl.fold (fun k _ acc -> k :: acc) dv.fields [] in
  List.iter (fun f -> clear_field dv f sub) fkeys

(* rebuild the winning document into minimongo (or remove it) and mark the view dirty *)
let recompute t cv id dv =
  (* a MONGO collection keeps its Object_id _id (the wire/seed carry the hex as a string) *)
  let id_val = if cv.oid then Bson.Object_id id else Bson.String id in
  if Hashtbl.length dv.exists_in = 0 && Hashtbl.length dv.hidden_by = 0 then begin
    (* gone from every sub → keyed delete (O(1) hash remove, not an O(n) selector scan) *)
    ignore (C.remove_id cv.store id);
    Hashtbl.remove cv.docs id
  end
  else if Hashtbl.length dv.hidden_by > 0 then
    (* optimistically deleted: absent from the visible store, but the view survives so dropping the
       sim (or a real removal) recomputes it back into existence / out entirely *)
    ignore (C.remove_id cv.store id)
  else begin
    (* still present: the full merged doc takes the place of the one in the store *)
    let kvs =
      Hashtbl.fold (fun f entries acc -> match entries with { gone = false; value; _ } :: _ -> (f, value) :: acc | _ -> acc) dv.fields []
    in
    C.put cv.store (Bson.Document (("_id", id_val) :: kvs))
  end;
  bump t cv

let doc_of cv id =
  match Hashtbl.find_opt cv.docs id with
  | Some dv -> dv
  | None ->
      let dv = { exists_in = Hashtbl.create 2; fields = Hashtbl.create 8; hidden_by = Hashtbl.create 1 } in
      Hashtbl.replace cv.docs id dv;
      dv

(* ---- the sub-tagged DDP data ops ------------------------------------------
   Internal *_u forms run under [t.lock]; the public ops below wrap them in [mutate]. *)

(* quiescence bookkeeping: [seed] marks a doc tentative for its sub; a live [added]/[changed] confirms
   (clears) it; [quiesce] (on the sub's first [ready]) drops whatever stayed tentative. *)
let mark_tentative_u t sub collection id =
  let set =
    match Hashtbl.find_opt t.tentative sub with
    | Some s -> s
    | None ->
        let s = Hashtbl.create 16 in
        Hashtbl.replace t.tentative sub s;
        s
  in
  Hashtbl.replace set (collection, id) ()

let confirm_u t sub collection id =
  match Hashtbl.find_opt t.tentative sub with Some s -> Hashtbl.remove s (collection, id) | None -> ()

(* added: this sub now includes [id] in [collection] with [fields] *)
let added_u t ~sub ~collection ~id ~fields =
  let _ = ensure_sub t sub in
  let cv = ensure_collection t collection in
  let dv = doc_of cv id in
  let prec = sub_prec t sub in
  Hashtbl.replace dv.exists_in sub prec;
  List.iter (fun (f, v) -> set_field dv f sub prec v) fields;
  track t sub collection id;
  recompute t cv id dv;
  confirm_u t sub collection id

(* changed: this sub updated [fields] / unset [cleared] of a doc *)
let changed_u t ~sub ~collection ~id ~fields ~cleared =
  let _ = ensure_sub t sub in
  let cv = ensure_collection t collection in
  let dv = doc_of cv id in
  let prec = sub_prec t sub in
  (* tolerate a [changed] for a doc this sub hasn't [added] yet — an out-of-order frame, or a real
     Meteor server re-confirming a doc via [changed] (e.g. after another sub had dropped it locally).
     Ensure this sub's membership + track it, so the row isn't lost and a following [quiesce] won't
     drop a still-live doc. For an already-present doc this is idempotent (same sub, same prec). *)
  Hashtbl.replace dv.exists_in sub prec;
  List.iter (fun (f, v) -> set_field dv f sub prec v) fields;
  (* a subscription takes back what it said of a field; a simulation, which is ahead of them all, says that it is not there *)
  List.iter (fun f -> if prec < 0 then set_field ~gone:true dv f sub prec Bson.Null else clear_field dv f sub) cleared;
  track t sub collection id;
  recompute t cv id dv;
  confirm_u t sub collection id

(* removed: this sub no longer includes [id] *)
let removed_u t ~sub ~collection ~id =
  match Hashtbl.find_opt t.collections collection with
  | None -> ()
  | Some cv -> (
      match Hashtbl.find_opt cv.docs id with
      | None -> ()
      | Some dv -> drop_sub_from_doc dv sub; untrack t sub collection id; recompute t cv id dv)

let added t ~sub ~collection ~id ~fields = mutate t (fun () -> added_u t ~sub ~collection ~id ~fields)

let changed t ~sub ~collection ~id ~fields ~cleared =
  mutate t (fun () -> changed_u t ~sub ~collection ~id ~fields ~cleared)

let removed t ~sub ~collection ~id = mutate t (fun () -> removed_u t ~sub ~collection ~id)

(* sub_stopped: drop everything this sub contributed (O(that sub's docs)) *)
let sub_stopped t sub =
  mutate t (fun () ->
      match Hashtbl.find_opt t.subs sub with
      | None -> ()
      | Some info ->
          Hashtbl.iter
            (fun _ (collection, id) ->
              match Hashtbl.find_opt t.collections collection with
              | Some cv -> (
                  match Hashtbl.find_opt cv.docs id with
                  | Some dv -> drop_sub_from_doc dv sub; recompute t cv id dv
                  | None -> ())
              | None -> ())
            info.contributed;
          Hashtbl.remove t.subs sub;
          Hashtbl.remove t.tentative sub)

(* ---- queries --------------------------------------------------------------- *)

(* as on the server: a limit of zero is none, and not all of them *)
let fetch t name ?selector ?sort ?(skip = 0) ?limit ?fields () : Bson.t array =
  match limit with
  | Some n when n <= 0 -> [||]
  | _ -> Array.of_list (C.fetch (C.find (store t name) ?selector ?sort ~skip:(max 0 skip) ?limit ?fields ()))

let%fixture one = function [| doc |] -> Some doc | _ -> None

(* ── merge store ── *)
let%test "added then fetch finds the merged doc" =
  let s = create () in
  added s ~sub:"a" ~collection:"items" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
  match one (fetch s "items" ()) with
  | Some d -> Bson.get d "_id" = Some (Bson.String "1") && Bson.get d "n" = Some (Bson.Int 1)
  | None -> false

let%test "earliest subscription wins a field conflict" =
  let s = create () in
  added s ~sub:"a" ~collection:"c" ~id:"1" ~fields:[ ("x", Bson.int 10) ];
  added s ~sub:"b" ~collection:"c" ~id:"1" ~fields:[ ("x", Bson.int 20) ];
  match one (fetch s "c" ()) with Some d -> Bson.get d "x" = Some (Bson.Int 10) | None -> false

let%test "progressive enrichment merges fields across subscriptions" =
  let s = create () in
  added s ~sub:"a" ~collection:"c" ~id:"1" ~fields:[ ("title", Bson.str "T") ];
  added s ~sub:"b" ~collection:"c" ~id:"1" ~fields:[ ("body", Bson.str "B") ];
  match one (fetch s "c" ()) with
  | Some d -> Bson.get d "title" = Some (Bson.String "T") && Bson.get d "body" = Some (Bson.String "B")
  | None -> false

let%test "doc survives while any subscription covers it, dropped when none do" =
  let s = create () in
  added s ~sub:"a" ~collection:"c" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
  added s ~sub:"b" ~collection:"c" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
  removed s ~sub:"a" ~collection:"c" ~id:"1";
  let still = Array.length (fetch s "c" ()) = 1 in
  removed s ~sub:"b" ~collection:"c" ~id:"1";
  still && Array.length (fetch s "c" ()) = 0

let%test "changed updates a field; sub_stopped drops the subscription's docs" =
  let s = create () in
  added s ~sub:"a" ~collection:"c" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
  changed s ~sub:"a" ~collection:"c" ~id:"1" ~fields:[ ("n", Bson.int 9) ] ~cleared:[];
  let updated = match one (fetch s "c" ()) with Some d -> Bson.get d "n" = Some (Bson.Int 9) | None -> false in
  sub_stopped s "a";
  updated && Array.length (fetch s "c" ()) = 0

(* ── edge cases proven covered ── *)
let%test "merge store: removed of an unknown id (and a double-remove) is a safe no-op" =
  let s = create () in
  removed s ~sub:"a" ~collection:"c" ~id:"ghost";
  (* never added *)
  added s ~sub:"a" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  removed s ~sub:"a" ~collection:"c" ~id:"x";
  removed s ~sub:"a" ~collection:"c" ~id:"x";
  (* double remove *)
  Array.length (fetch s "c" ()) = 0

let%test "changed: a changed for a doc this sub never added creates it (Meteor-tolerant, not dropped)" =
  let s = create () in
  changed s ~sub:"a" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ] ~cleared:[];
  match fetch s "c" () with [| d |] -> Bson.get d "v" = Some (Bson.Int 1) | _ -> false

(* aggregation over a collection, with $lookup / $unionWith foreign collections resolved across the
   client's OTHER collections — the same multi-collection joins the server does, now on the client.
   One lock acquisition = a consistent multi-collection snapshot (the pipeline is pure compute; the
   inner minimongo calls take only their own leaf locks). *)
let aggregate t name (pipeline : Bson.t list) : Bson.t array =
  with_lock t (fun () ->
      let cv = ensure_collection t name in
      let others name = match Hashtbl.find_opt t.collections name with Some o -> o.store | None -> C.plain () in
      Array.of_list (C.aggregate ~others cv.store pipeline))

(* ── client-side aggregation across the cache's many collections ── *)
let%test "client aggregate: $lookup joins across the client's collections" =
  let s = create () in
  added s ~sub:"x" ~collection:"customers" ~id:"c7" ~fields:[ ("name", Bson.str "Ada") ];
  added s ~sub:"x" ~collection:"orders" ~id:"o1" ~fields:[ ("cust", Bson.str "c7") ];
  match
    Array.to_list
      (aggregate s "orders"
         [ Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "customers"); ("localField", Bson.str "cust");
                                       ("foreignField", Bson.str "_id"); ("as", Bson.str "c") ]) ] ])
  with
  | [ row ] -> (match Bson.get row "c" with Some (Bson.Array [ cust ]) -> Bson.get cust "name" = Some (Bson.String "Ada") | _ -> false)
  | _ -> false

(* SSR / hydration seed: install docs into a collection as if from one sub. One atomic section, so
   the whole burst fires each touched collection ONCE (O(W), not O(W²) re-snapshots). *)
let seed t ~sub ~collection (docs : Bson.t list) =
  let id_of kvs =
    match List.assoc_opt "_id" kvs with Some (Bson.String s) | Some (Bson.Object_id s) -> Some s | _ -> None
  in
  (* FIRST pass: if ANY doc carries an Object_id _id, this collection is MONGO — set [oid] ONCE, up
     front, so a doc seeded AHEAD of the first Object_id isn't materialized with a String _id and left
     mistyped (a mixed or legacy-ordered batch; the RX6 typed-_id invariant must hold for the whole
     group, not just the docs after the first typed one). *)
  let mongo =
    List.exists
      (fun d ->
        match d with
        | Bson.Document kvs -> ( match List.assoc_opt "_id" kvs with Some (Bson.Object_id _) -> true | _ -> false)
        | _ -> false)
      docs
  in
  mutate t (fun () ->
      if mongo then (ensure_collection t collection).oid <- true;
      List.iter
        (fun d ->
          match d with
          | Bson.Document kvs -> (
              (* a string OR Object_id _id is accepted; a doc with no usable _id is skipped (never "") *)
              match id_of kvs with
              | None -> ()
              | Some id ->
                  let fields = List.filter (fun (k, _) -> k <> "_id") kvs in
                  added_u t ~sub ~collection ~id ~fields;
                  mark_tentative_u t sub collection id (* tentative until the live snapshot confirms *))
          | _ -> ())
        docs)

(* ── coalescing: a burst of mutations notifies each reactive view ONCE, not per-doc (the O(W^2)
   subscription-replay guard) ── *)
let%test "merge store: a seed burst fires a view's listeners ONCE (coalesced, not W times)" =
  let box = create () in
  let fires = ref 0 in
  let _ = on_change box "tasks" (fun () -> incr fires) in
  seed box ~sub:"s1" ~collection:"tasks"
    [ Bson.doc [ ("_id", Bson.str "a") ]; Bson.doc [ ("_id", Bson.str "b") ]; Bson.doc [ ("_id", Bson.str "c") ] ];
  !fires = 1

(* ── MONGO-idGeneration collections: the typed Object_id _id survives on the client ── *)
let%test "MONGO collection: a seeded Object_id _id survives the merge + a live change (not coerced)" =
  let s = create () in
  let oid = String.make 24 'a' in
  seed s ~sub:"s1" ~collection:"things" [ Bson.doc [ ("_id", Bson.Object_id oid); ("n", Bson.int 1) ] ];
  let is_oid () =
    match one (fetch s "things" ()) with
    | Some d -> ( match Bson.get d "_id" with Some (Bson.Object_id x) -> x = oid | _ -> false)
    | None -> false
  in
  let seeded = is_oid () in
  (* a live change carries the id as a hex STRING on the wire; the collection stays MONGO so the _id
     is reconstructed as Object_id (so find/$lookup by _id keep matching the server) *)
  changed s ~sub:"s1" ~collection:"things" ~id:oid ~fields:[ ("n", Bson.int 2) ] ~cleared:[];
  seeded && is_oid ()
  && (match one (fetch s "things" ()) with Some d -> Bson.get d "n" = Some (Bson.Int 2) | None -> false)

let%test "MONGO collection: a String-_id doc seeded BEFORE an Object_id doc is still typed Object_id (mixed batch)" =
  let s = create () in
  let a = String.make 24 'a' and b = String.make 24 'b' in
  (* the String-_id doc comes FIRST; an Object_id doc follows in the SAME group → whole collection MONGO *)
  seed s ~sub:"s1" ~collection:"things" [ Bson.doc [ ("_id", Bson.str a) ]; Bson.doc [ ("_id", Bson.Object_id b) ] ];
  (* every doc must read back with an Object_id _id, and a find BY Object_id must match the first one *)
  let all_typed =
    Array.for_all (fun d -> match Bson.get d "_id" with Some (Bson.Object_id _) -> true | _ -> false) (fetch s "things" ())
  in
  let found = fetch s "things" ~selector:(Bson.doc [ ("_id", Bson.Object_id a) ]) () in
  all_typed && Array.length found = 1

let%test "seed: a duplicate _id within one group resolves to a single row (union of fields)" =
  let s = create () in
  seed s ~sub:"a" ~collection:"c"
    [ Bson.doc [ ("_id", Bson.str "d"); ("x", Bson.int 1) ]; Bson.doc [ ("_id", Bson.str "d"); ("y", Bson.int 2) ] ];
  match fetch s "c" () with
  | [| row |] -> Bson.get row "x" = Some (Bson.Int 1) && Bson.get row "y" = Some (Bson.Int 2)
  | _ -> false

let%test "multicore: an SSR-shared store survives concurrent domain seeds + deltas + reads, exactly" =
  let s = create () in
  let listener_fires = Atomic.make 0 in
  let _ = on_change s "c" (fun () -> Atomic.incr listener_fires) in
  let domains =
    List.init 4 (fun w ->
        Domain.spawn (fun () ->
            let sub = "s" ^ string_of_int w in
            (* a seed burst + live deltas + interleaved reads, per domain on ITS OWN sub *)
            seed s ~sub ~collection:"c"
              (List.init 25 (fun k -> Bson.doc [ ("_id", Bson.str (Printf.sprintf "%d-%d" w k)) ]));
            for k = 0 to 24 do
              let id = Printf.sprintf "%d-%d" w k in
              changed s ~sub ~collection:"c" ~id ~fields:[ ("v", Bson.int k) ] ~cleared:[];
              ignore (fetch s "c" ())
            done;
            (* drop the odd ones *)
            for k = 0 to 24 do
              if k mod 2 = 1 then removed s ~sub ~collection:"c" ~id:(Printf.sprintf "%d-%d" w k)
            done))
  in
  List.iter Domain.join domains;
  (* 4 domains × 13 surviving (even k of 0..24) = 52; every fire happened outside the lock *)
  Array.length (fetch s "c" ()) = 52 && Atomic.get listener_fires > 0

(* on a sub's first [ready], drop any doc it SEEDED but the live snapshot didn't re-confirm — the
   quiescence pass that keeps SSR fast-render from leaving stale rows behind.

   Correctness rests on the DDP contract that the server sends ALL of a publication's initial documents
   BEFORE [ready] (and the wire preserves order), so by the time the client handles [ready] it has
   already applied every confirming [added]. fennec honors this by replaying the initial set
   synchronously inside [run_publication] before emitting ready — for both the in-memory backend and
   the native change-stream driver (ready-after-data). A backend that emitted [ready] before its
   replay would violate the contract and could drop a valid seeded doc here. *)
let quiesce t sub =
  mutate t (fun () ->
      match Hashtbl.find_opt t.tentative sub with
      | None -> ()
      | Some set ->
          Hashtbl.iter (fun (collection, id) () -> removed_u t ~sub ~collection ~id) set;
          Hashtbl.remove t.tentative sub)

(* ── seed↔live quiescence: SSR-seeded docs the live snapshot doesn't re-confirm are dropped ── *)
let%test "quiesce: a seeded doc the live snapshot doesn't re-confirm is dropped on ready" =
  let s = create () in
  seed s ~sub:"s1" ~collection:"c"
    [ Bson.doc [ ("_id", Bson.str "D"); ("n", Bson.int 1) ]; Bson.doc [ ("_id", Bson.str "E"); ("n", Bson.int 2) ] ];
  let both = Array.length (fetch s "c" ()) = 2 in
  (* the live snapshot re-confirms only D; E was deleted server-side between SSR and the socket *)
  added s ~sub:"s1" ~collection:"c" ~id:"D" ~fields:[ ("n", Bson.int 1) ];
  quiesce s "s1";
  let only_d =
    match Array.to_list (fetch s "c" ()) with [ d ] -> Bson.get d "_id" = Some (Bson.String "D") | _ -> false
  in
  both && only_d

let%test "quiesce: a live `changed` also confirms a seeded doc (kept, not dropped)" =
  let s = create () in
  seed s ~sub:"s1" ~collection:"c" [ Bson.doc [ ("_id", Bson.str "D"); ("n", Bson.int 1) ] ];
  changed s ~sub:"s1" ~collection:"c" ~id:"D" ~fields:[ ("n", Bson.int 9) ] ~cleared:[];
  quiesce s "s1";
  (match Array.to_list (fetch s "c" ()) with [ d ] -> Bson.get d "n" = Some (Bson.Int 9) | _ -> false)

(* ---- persistence snapshot (PWA tier 2) --------------------------------------
   Extract ONE subscription's current contribution, grouped by collection — exactly the SEED format,
   so a snapshot persisted offline restores through the same seed → tentative → quiesce path SSR
   hydration uses (the live reconnect then re-confirms survivors and prunes the dead). Only the
   SUB'S OWN field values are taken (its entries in each precedence list), so restoring re-creates
   what this sub would have been sent — not other subs' (or a simulation's) overlays. *)
let snapshot_sub t ~(sub : string) : (string * Bson.t list) list =
  with_lock t (fun () ->
      match Hashtbl.find_opt t.subs sub with
      | None -> []
      | Some info ->
          let by_coll : (string, Bson.t list ref) Hashtbl.t = Hashtbl.create 4 in
          Hashtbl.iter
            (fun _ (collection, id) ->
              match Hashtbl.find_opt t.collections collection with
              | None -> ()
              | Some cv -> (
                  match Hashtbl.find_opt cv.docs id with
                  | None -> ()
                  | Some dv ->
                      if Hashtbl.mem dv.exists_in sub then begin
                        let fields =
                          Hashtbl.fold
                            (fun f entries acc ->
                              match List.find_opt (fun e -> e.sub = sub) entries with
                              | Some e -> (f, e.value) :: acc
                              | None -> acc)
                            dv.fields []
                        in
                        let id_val = if cv.oid then Bson.Object_id id else Bson.String id in
                        let doc = Bson.Document (("_id", id_val) :: fields) in
                        let bucket =
                          match Hashtbl.find_opt by_coll collection with
                          | Some r -> r
                          | None ->
                              let r = ref [] in
                              Hashtbl.replace by_coll collection r;
                              r
                        in
                        bucket := doc :: !bucket
                      end))
            info.contributed;
          Hashtbl.fold (fun coll docs acc -> (coll, !docs) :: acc) by_coll [])

(* ── PWA persistence primitives: snapshot_sub (tier 2) + the outbox codec & stub replay (tier 3) ── *)
let%test "snapshot_sub: round-trips through the seed path; takes only the sub's own fields; tentative on restore" =
  let s = create () in
  added s ~sub:"a" ~collection:"tasks" ~id:"t1" ~fields:[ ("title", Bson.str "x") ];
  added s ~sub:"a" ~collection:"notes" ~id:"n1" ~fields:[ ("body", Bson.str "y") ];
  (* another sub overlays a field on t1 — the snapshot of "a" must NOT carry it *)
  added s ~sub:"other" ~collection:"tasks" ~id:"t1" ~fields:[ ("extra", Bson.int 9) ];
  let groups = snapshot_sub s ~sub:"a" in
  let restored = create () in
  List.iter (fun (collection, docs) -> seed restored ~sub:"a" ~collection docs) groups;
  let t1 = fetch restored "tasks" ~selector:(Bson.doc [ ("_id", Bson.str "t1") ]) () in
  let n1 = fetch restored "notes" () in
  Array.length t1 = 1
  && Bson.get t1.(0) "title" = Some (Bson.String "x")
  && Bson.get t1.(0) "extra" = None (* the other sub's overlay stayed out *)
  && Array.length n1 = 1
  (* restored docs are TENTATIVE: a quiesce with no re-confirmation prunes them (died while away) *)
  && (quiesce restored "a";
      Array.length (fetch restored "tasks" ()) = 0)

(* ---- optimistic simulation (latency compensation) --------------------------
   A method stub's writes ride a SIM SUB: a virtual subscription from the negative precedence band,
   so its field values win over every real subscription instantly — and "rollback" when the server's
   [updated] arrives is just {!sub_stopped}: the precedence fallthrough this store already implements
   reveals server truth with no bespoke undo machinery. Deletes need their own axis (precedence can't
   express absence): {!sim_hide} tombstones a doc until the sim drops. *)

(* register [sub] as a simulation: top precedence, later sims over earlier (per field) *)
let begin_sim t sub =
  with_lock t (fun () ->
      if not (Hashtbl.mem t.subs sub) then begin
        t.sim_seq <- t.sim_seq - 1;
        Hashtbl.replace t.subs sub { order = t.sim_seq; contributed = Hashtbl.create 16 }
      end)

(* ── optimistic simulation: a sim sub wins, rolls back via sub_stopped, and can hide (delete) ── *)
let%test "sim: a simulation's field wins over the real sub; dropping it reveals server truth" =
  let s = create () in
  added s ~sub:"real" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  begin_sim s "sim:m1";
  changed s ~sub:"sim:m1" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 99) ] ~cleared:[];
  let optimistic = match fetch s "c" () with [| d |] -> Bson.get d "v" = Some (Bson.Int 99) | _ -> false in
  sub_stopped s "sim:m1";
  let revealed = match fetch s "c" () with [| d |] -> Bson.get d "v" = Some (Bson.Int 1) | _ -> false in
  optimistic && revealed

let%test "sim: a LATER simulation wins over an earlier one on the same field" =
  let s = create () in
  begin_sim s "sim:a";
  begin_sim s "sim:b";
  added s ~sub:"sim:a" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  changed s ~sub:"sim:b" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 2) ] ~cleared:[];
  match fetch s "c" () with [| d |] -> Bson.get d "v" = Some (Bson.Int 2) | _ -> false

(* ── server-wins under BUGGY stubs: the reveal (sub_stopped) is the arbiter, whatever the stub did ── *)
let%test "server-wins: a PHANTOM optimistic insert (server never created it) vanishes at reveal" =
  let s = create () in
  begin_sim s "sim:m";
  added s ~sub:"sim:m" ~collection:"c" ~id:"ghost" ~fields:[ ("v", Bson.int 1) ];
  let shown = Array.length (fetch s "c" ()) = 1 in
  sub_stopped s "sim:m";
  (* [updated] arrived; no real sub ever confirmed "ghost" *)
  shown && Array.length (fetch s "c" ()) = 0

let%test "server-wins: conflicting stub values lose to the server's, and stub-only junk fields vanish" =
  let s = create () in
  added s ~sub:"real" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  begin_sim s "sim:m";
  (* a buggy stub: wrong value AND a field the server never writes *)
  changed s ~sub:"sim:m" ~collection:"c" ~id:"x"
    ~fields:[ ("v", Bson.int 999); ("junk", Bson.str "oops") ]
    ~cleared:[];
  (* the server's true delta lands (fence-ordered) BEFORE updated *)
  changed s ~sub:"real" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 2) ] ~cleared:[];
  let optimistic =
    match fetch s "c" () with
    | [| d |] -> Bson.get d "v" = Some (Bson.Int 999) && Bson.get d "junk" = Some (Bson.String "oops")
    | _ -> false
  in
  sub_stopped s "sim:m";
  let revealed =
    match fetch s "c" () with
    | [| d |] -> Bson.get d "v" = Some (Bson.Int 2) && Bson.get d "junk" = None
    | _ -> false
  in
  optimistic && revealed

let%test "server-wins: overlapping in-flight simulations resolve independently, in any updated order" =
  let s = create () in
  added s ~sub:"real" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  begin_sim s "sim:m1";
  begin_sim s "sim:m2";
  changed s ~sub:"sim:m1" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 10) ] ~cleared:[];
  changed s ~sub:"sim:m2" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 20) ] ~cleared:[];
  let v () = match fetch s "c" () with [| d |] -> Bson.get d "v" | _ -> None in
  let later_wins = v () = Some (Bson.Int 20) in
  sub_stopped s "sim:m1";
  (* m1's updated first: m2's overlay still stands *)
  let m2_stands = v () = Some (Bson.Int 20) in
  sub_stopped s "sim:m2";
  let truth = v () = Some (Bson.Int 1) in
  later_wins && m2_stands && truth

(* optimistically DELETE [id] for the duration of [sub] (a sim registered via {!begin_sim}): the doc
   leaves the visible store but its view survives — dropping the sim restores it (unless a real
   removal landed meanwhile, in which case it stays gone) *)
let sim_hide t ~sub ~collection ~id =
  mutate t (fun () ->
      match Hashtbl.find_opt t.collections collection with
      | None -> ()
      | Some cv -> (
          match Hashtbl.find_opt cv.docs id with
          | None -> ()
          | Some dv ->
              Hashtbl.replace dv.hidden_by sub ();
              track t sub collection id;
              recompute t cv id dv))

let%test "sim_hide: an optimistic delete hides the doc; dropping the sim restores it — unless really gone" =
  let s = create () in
  added s ~sub:"real" ~collection:"c" ~id:"x" ~fields:[ ("v", Bson.int 1) ];
  added s ~sub:"real" ~collection:"c" ~id:"y" ~fields:[ ("v", Bson.int 2) ];
  begin_sim s "sim:m";
  sim_hide s ~sub:"sim:m" ~collection:"c" ~id:"x";
  sim_hide s ~sub:"sim:m" ~collection:"c" ~id:"y";
  let hidden = Array.length (fetch s "c" ()) = 0 in
  (* the server really removed y meanwhile; x it kept *)
  removed s ~sub:"real" ~collection:"c" ~id:"y";
  sub_stopped s "sim:m";
  let after = fetch s "c" () in
  hidden && Array.length after = 1
  && (match Bson.get after.(0) "_id" with Some (Bson.String "x") -> true | _ -> false)

(* on reconnect: re-mark everything [sub] currently holds as tentative, so the resubscription's fresh
   snapshot (which re-adds the still-present docs, confirming them) plus the [ready] {!quiesce} drops
   whatever the server stopped sending during the outage — the same quiescence pass that heals the
   SSR seed, reused to heal the cache after a dropped socket. *)
let resync_begin t sub =
  with_lock t (fun () ->
      match Hashtbl.find_opt t.subs sub with
      | None -> ()
      | Some info -> Hashtbl.iter (fun _ (collection, id) -> mark_tentative_u t sub collection id) info.contributed)

(* ── reconnect resync: resync_begin + quiesce heals the cache (drops docs the server no longer sends) ── *)
let%test "resync_begin + quiesce drops a doc the post-reconnect snapshot no longer includes" =
  let s = create () in
  added s ~sub:"s1" ~collection:"c" ~id:"D" ~fields:[ ("n", Bson.int 1) ];
  added s ~sub:"s1" ~collection:"c" ~id:"E" ~fields:[ ("n", Bson.int 2) ];
  (* reconnect: re-mark all of s1's docs tentative; the resubscription re-adds only D (E was deleted
     during the outage), then quiesce on the new ready *)
  resync_begin s "s1";
  added s ~sub:"s1" ~collection:"c" ~id:"D" ~fields:[ ("n", Bson.int 1) ];
  quiesce s "s1";
  match Array.to_list (fetch s "c" ()) with
  | [ d ] -> Bson.get d "_id" = Some (Bson.String "D")
  | _ -> false
