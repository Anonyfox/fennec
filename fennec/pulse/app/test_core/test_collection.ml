(* The data verbs (create / save / delete / get / all / find) + transaction end to end over the ambient
   in-memory backend (MONGO_URL=:memory: under a real Eio switch, which also exercises Tx's Eio path).
   create mints an id and persists; save persists a change (the transition mechanism); transaction rolls
   back on raise; delete removes. The [@workflow]/@after sugar is tested in the workflow ppx test. *)

let () = Unix.putenv "MONGO_URL" ":memory:"

module Pulse = Fennec_pulse_app

type t = { id : string; name : string; status : string } [@@deriving model]

let collection = Def.v "widgets" codec

module Card = struct
  type t = { id : string; title : string; [@trim] due : string option; tags : string list } [@@deriving model]
end

let cards = Def.v "cards" Card.codec
let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_mongo_dynamic.Dynamic.set_switch sw;

  (* create returns the stored aggregate with a minted id *)
  let w = Pulse.create collection { id = ""; name = "a"; status = "new" } in
  check "create mints an id" (w.id <> "");
  check "create persisted" (match Pulse.get collection w.id with Some x -> x.name = "a" && x.status = "new" | None -> false);

  (* save persists a full aggregate by _id (the transition mechanism) and returns it *)
  let w2 = Pulse.save collection { w with status = "active" } in
  check "save returns the new value" (w2.status = "active");
  check "save persisted by _id" (match Pulse.get collection w.id with Some x -> x.status = "active" | None -> false);
  (* a value whose id isn't stored yet is inserted under that id — a save is never silently dropped *)
  let keyed = Pulse.save collection { id = "user-42"; name = "prefs"; status = "on" } in
  check "save of an unstored id inserts it under that id"
    (keyed.id = "user-42" && match Pulse.get collection "user-42" with Some x -> x.status = "on" | None -> false);
  ignore (Pulse.delete collection keyed);

  (* what the value has no more, the stored document loses; what the model does not know of, it keeps *)
  let card = Pulse.create cards { id = ""; title = " Dig "; due = Some "Monday"; tags = [ "sand"; "night" ] } in
  check "create gives back what is stored" (card.title = "Dig" && Pulse.get cards card.id = Some card);
  let raw = Pulse.T.collection (Pulse.collection cards) in
  ignore (Pulse.R.Collection.update raw (Bson.doc []) (Bson.doc [ ("$set", Bson.doc [ ("legacy", Bson.int 7) ]) ]));
  ignore (Pulse.save cards { card with due = None; tags = [] });
  check "save clears a None and an empty list" (Pulse.get cards card.id = Some { card with due = None; tags = [] });
  check "and leaves a field alone that the model does not have"
    (Option.bind (Pulse.R.Collection.find_one raw ()) (fun stored -> Bson.get_int stored "legacy") = Some 7);

  (* transaction rolls back on raise — the create inside vanishes (atomicity at the facade level) *)
  (try Pulse.transaction (fun () -> ignore (Pulse.create collection { id = ""; name = "ghost"; status = "x" }); failwith "boom")
   with Failure _ -> ());
  check "transaction rollback reverts the create" (List.length (Pulse.all collection) = 1);

  (* delete removes by id *)
  Pulse.delete collection w2;
  check "delete removed it" (Pulse.get collection w.id = None);

  (* all / find one-shot reads *)
  ignore (Pulse.create collection { id = ""; name = "x"; status = "new" });
  ignore (Pulse.create collection { id = ""; name = "y"; status = "active" });
  check "all returns every aggregate" (List.length (Pulse.all collection) = 2);
  check "find ~where filters" (List.length (Pulse.find collection ~where:[ Filter.raw (Bson.doc [ ("status", Bson.str "new") ]) ] ()) = 1);

  (* ordered + windowed one-shot reads, in the engine — the facade and the model verbs' seam alike *)
  ignore (Pulse.create collection { id = ""; name = "z"; status = "new" });
  let names xs = List.map (fun (w : t) -> w.name) xs in
  let by_name_desc = Sort.(by [ desc Fields.name ]) in
  check "find ~sort orders" (names (Pulse.find collection ~sort:by_name_desc ()) = [ "z"; "y"; "x" ]);
  check "find ~skip ~limit windows the ordered result"
    (names (Pulse.find collection ~sort:by_name_desc ~skip:1 ~limit:1 ()) = [ "y" ]);
  let is_new = [ Filter.raw (Bson.doc [ ("status", Bson.str "new") ]) ] in
  check "model where: filter + sort + limit" (names (Coll_writer.where collection ~sort:by_name_desc ~limit:1 is_new) = [ "z" ]);
  check "model find_one honours ~sort (the first in order, not insertion)"
    ((Option.map (fun (w : t) -> w.name)) (Coll_writer.find_one collection ~sort:Sort.(by [ asc Fields.name ]) is_new) = Some "x");
  check "model find_one: no match is None" (Coll_writer.find_one collection [ Filter.raw (Bson.doc [ ("status", Bson.str "gone") ]) ] = None);
  check "model all: ordered + windowed" (names (Coll_writer.all collection ~sort:by_name_desc ~skip:2 ()) = [ "x" ]);

  (* a WINDOWED publication — Meteor's find(q, {sort, limit}), the size chosen by the subscription's
     params: the subscriber gets the window, and a newer row pushes the oldest out of it *)
  let newest = Publication.define "widgets.newest" ~params:(Sift.a1 Sift.int) in
  Pulse.publish_with newest collection ~sort:by_name_desc ~limit:(fun n -> n) ~where:(fun ~user_id:_ _ -> is_new);
  let window : (string, string) Hashtbl.t = Hashtbl.create 4 in
  let name_of fields = match List.assoc_opt "name" fields with Some (Bson.String s) -> s | _ -> "?" in
  let _h =
    Pulse.R.run_publication "widgets.newest" ~user_id:None ~params:[ Bson.Int 2 ] ~on:(function
      | Fennec_pulse.Reactive.Added { id; fields; _ } -> Hashtbl.replace window id (name_of fields)
      | Fennec_pulse.Reactive.Removed { id; _ } -> Hashtbl.remove window id
      | Fennec_pulse.Reactive.Changed _ -> ())
  in
  let shown () = List.sort compare (Hashtbl.fold (fun _ n acc -> n :: acc) window []) in
  check "a windowed publication delivers its sorted window (2 newest by name)" (shown () = [ "x"; "z" ]);
  ignore (Pulse.create collection { id = ""; name = "zz"; status = "new" });
  check "a row entering the window pushes the last one out" (shown () = [ "z"; "zz" ]);
  check "publish ?name: one collection, several publications"
    (List.mem "widgets.newest" (Pulse.R.publications ()));
  (* params the publication's codec refuses (a hand-made client) see nothing, rather than everything *)
  let stray = ref 0 in
  let _h2 =
    Pulse.R.run_publication "widgets.newest" ~user_id:None ~params:[ Bson.String "lots" ] ~on:(function
      | Fennec_pulse.Reactive.Added _ -> incr stray | _ -> ())
  in
  check "a subscription whose params don't fit the codec gets an empty window" (!stray = 0);

  Printf.printf "all facade data-verb tests passed\n%!"
