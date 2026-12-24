(* The transparent transaction over the REAL burrow (embedded LMDB) backend — the native-rollback path
   ([begin_txn]/[commit_txn]/[abort_txn] holding one LMDB parent txn for the whole workflow): commit on
   return, roll back on raise (insert / update / remove), read-your-writes, and nested-flatten — plus
   collection handles resolved INSIDE the transaction (the outbox's per-enqueue lookup, a workflow's
   second collection): an existing one must not wait on the write lock the open txn holds, a brand-new
   one is refused fast (LMDB can't create a sub-DB under an open write txn), and one opened by a boot
   step is usable in-tx. Runs UNDER an Eio scheduler (the engine's writer fiber needs the switch),
   MONGO_URL pointed at a temp burrow:// directory — so this exercises the durable backend, not
   :memory:. Every in-tx handle case is time-bounded, so a deadlock FAILS instead of hanging. *)

let tmp =
  let d = Filename.concat (Filename.get_temp_dir_name ()) ("fennec_txburrow_" ^ string_of_int (Unix.getpid ())) in
  (try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  d

let () = Unix.putenv "MONGO_URL" ("burrow://" ^ tmp ^ "/db")

module Dyn = Fennec_mongo_dynamic
module Tx = Dyn.Tx
module D = Dyn.Dynamic
module B = Bson

let q = Fennec_mongo_backend.query ()
let person name = B.doc [ ("name", B.str name) ]

exception Boom

let contains hay ndl =
  let hl = String.length hay and nl = String.length ndl in
  let rec at i = i + nl <= hl && (String.sub hay i nl = ndl || at (i + 1)) in
  at 0

let check msg cond =
  if cond then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  D.set_switch sw;
  (* a deadlock must FAIL the suite, never hang it: every in-transaction handle case runs bounded *)
  let bounded msg f =
    match Eio.Time.with_timeout (Eio.Stdenv.clock env) 5.0 (fun () -> Ok (f ())) with
    | Ok v -> v
    | Error `Timeout -> check (msg ^ " (deadlocked: no progress in 5 s)") false; assert false
  in
  let coll n = D.collection ~name:n () in
  let count c = List.length (D.find c q) in
  let names c =
    D.find c q
    |> List.filter_map (fun d -> match B.get d "name" with Some (B.String s) -> Some s | _ -> None)
    |> List.sort compare
  in

  (* 1. commit: writes persist after a successful transaction *)
  let c = coll "p1" in
  Tx.run (fun () ->
      ignore (D.insert c (person "ada"));
      ignore (D.insert c (person "bob")));
  check "burrow: commit persists writes" (count c = 2);

  (* 2. read-your-writes: inside the transaction, reads see the pending writes (the held LMDB txn) *)
  let c = coll "p2" in
  Tx.run (fun () ->
      ignore (D.insert c (person "ada"));
      check "burrow: read-your-writes" (count c = 1));

  (* 3. rollback on raise: inserts vanish, pre-transaction data survives *)
  let c = coll "p3" in
  ignore (D.insert c (person "seed"));
  (try Tx.run (fun () -> ignore (D.insert c (person "ada")); ignore (D.insert c (person "bob")); raise Boom) with Boom -> ());
  check "burrow: rollback reverts inserts (pre-tx data kept)" (names c = [ "seed" ]);

  (* 4. update rollback: a modified document returns to its pre-image *)
  let c = coll "p4" in
  ignore (D.insert c (person "ada"));
  (try
     Tx.run (fun () ->
         ignore (D.update c ~multi:true ~upsert:false (person "ada") (B.doc [ ("$set", B.doc [ ("name", B.str "eve") ]) ]));
         check "burrow: update visible in-tx" (names c = [ "eve" ]);
         raise Boom)
   with Boom -> ());
  check "burrow: rollback reverts update" (names c = [ "ada" ]);

  (* 5. remove rollback: a removed document comes back *)
  let c = coll "p5" in
  ignore (D.insert c (person "ada"));
  (try
     Tx.run (fun () ->
         ignore (D.remove c (person "ada"));
         check "burrow: remove visible in-tx" (count c = 0);
         raise Boom)
   with Boom -> ());
  check "burrow: rollback reverts remove" (names c = [ "ada" ]);

  (* 6. nested transactions flatten onto ONE parent txn: the OUTER rollback reverts the inner too *)
  let c = coll "p6" in
  (try
     Tx.run (fun () ->
         ignore (D.insert c (person "outer"));
         Tx.run (fun () -> ignore (D.insert c (person "inner")));
         check "burrow: nested both visible" (count c = 2);
         raise Boom)
   with Boom -> ());
  check "burrow: outer rollback reverts nested inner writes" (count c = 0);

  (* 7. a handle RESOLVED INSIDE the transaction to a collection that already exists — the outbox's
     shape ([D.collection ~name] on every enqueue) and a workflow's second collection. The open
     parent txn holds the engine's write lock; the lookup must not wait on it. *)
  ignore (coll "p7a");
  ignore (D.insert (coll "p7b") (person "seed"));
  bounded "burrow: an existing collection resolved in-tx" (fun () ->
      Tx.run (fun () ->
          ignore (D.insert (coll "p7a") (person "ada"));
          ignore (D.insert (coll "p7b") (person "bob"))));
  check "burrow: an existing collection resolved in-tx commits" (count (coll "p7a") = 1 && count (coll "p7b") = 2);

  (* 8. a collection that does NOT exist yet, first touched inside the transaction: creating it is DDL
     (a new LMDB sub-DB), which LMDB cannot open while the workflow's write txn is held. It must fail
     FAST with an explanation (and roll the workflow back, releasing the engine), never hang. *)
  let outcome =
    bounded "burrow: a brand-new collection in-tx" (fun () ->
        try
          Tx.run (fun () ->
              ignore (D.insert (coll "p8a") (person "first"));
              ignore (D.insert (coll "p8_new") (person "second")));
          `Committed
        with Failure msg -> `Refused msg)
  in
  (match outcome with
   | `Refused msg ->
     check "burrow: new-collection-in-tx refusal names the collection" (contains msg "p8_new")
   | `Committed -> check "burrow: new-collection-in-tx must be refused, not silently created" false);
  check "burrow: the refused workflow rolled back" (count (coll "p8a") = 0);
  ignore (D.insert (coll "p8a") (person "after"));
  check "burrow: the engine is free again after the refusal" (count (coll "p8a") = 1);

  (* 9. the cure: a collection opened by a boot step ([on_boot], run by the data layer's boot before
     the app's on_start — how the facade opens every declared collection) is usable for the FIRST time
     inside a transaction. Steps run in registration order. *)
  let order = ref [] in
  Dyn.on_boot (fun () -> order := "first" :: !order; ignore (coll "p9_declared"));
  Dyn.on_boot (fun () -> order := "second" :: !order);
  Dyn.boot ~sw ~net:(Eio.Stdenv.net env) ();
  check "burrow: boot runs on_boot steps in registration order" (List.rev !order = [ "first"; "second" ]);
  bounded "burrow: a boot-opened collection, first used in-tx" (fun () ->
      Tx.run (fun () ->
          ignore (D.insert (coll "p8a") (person "x"));
          ignore (D.insert (coll "p9_declared") (person "y"))));
  check "burrow: a boot-opened collection's first in-tx use commits" (count (coll "p9_declared") = 1);

  (* 10. an index and a validator take the write lock that the workflow holds, too: refused at once, not
     waited for. Afterwards they are made. *)
  let c = coll "p10" in
  let by_name = B.doc [ ("name", B.int 1) ] in
  let schema =
    [ ("an index", fun () -> D.ensure_index c ~name:"by_name" ~keys:by_name ~unique:false ~sparse:false);
      ("a validator", fun () -> D.ensure_validator c (Some (B.doc [ ("name", B.doc [ ("$type", B.str "string") ]) ])));
      ("the end of an index", fun () -> D.drop_index c ~name:"by_name") ]
  in
  List.iter
    (fun (what, change) ->
      let refused =
        bounded ("burrow: " ^ what ^ " in-tx") (fun () ->
            match Tx.run (fun () -> ignore (D.insert c (person "ada")); change ()) with
            | () -> false
            | exception Failure why -> contains why "before the workflow runs")
      in
      check ("burrow: " ^ what ^ " in-tx is refused, and says what to do") refused;
      check "burrow: the refused workflow rolled back" (count c = 0);
      bounded ("burrow: " ^ what ^ " after it") change)
    schema;
  check "burrow: the index is gone at the end" (not (List.mem "by_name" (D.index_names c)));

  Printf.printf "all burrow transaction tests passed\n%!"
