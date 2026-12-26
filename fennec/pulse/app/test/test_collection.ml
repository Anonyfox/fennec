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

module Den = struct
  type t = { id : string; name : string; score : float; secret : string; visits : string list } [@@deriving model]

  let card = [%fields name; score]
end

let dens = Def.v "dens" Den.codec

module Box = struct
  type t = { id : string; eggs : int [@check ((fun n -> n mod 6 = 0), "comes in sixes")] } [@@deriving model]
end

let boxes = Def.v "boxes" Box.codec

module Sum = struct
  type t = { good : bool; [@key "_id"] dens : int; score : float } [@@deriving model]
end

(* what [f] writes to stderr, and what it returns *)
let hearing f =
  let file, out = Filename.open_temp_file "stderr" "" and before = Unix.dup Unix.stderr in
  Unix.dup2 (Unix.descr_of_out_channel out) Unix.stderr;
  let v = Fun.protect f ~finally:(fun () -> flush stderr; Unix.dup2 before Unix.stderr; Unix.close before; close_out out) in
  let said = In_channel.with_open_bin file In_channel.input_all in
  Sys.remove file;
  (v, said)

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_data.open_on sw;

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

  (* what has no id yet is new, as it is to [create]: under the id "" the second would take the place of the first *)
  let ada = Pulse.save cards { card with id = ""; due = Some "monday" } and bob = Pulse.save cards { card with id = ""; due = None } in
  check "saving two values without an id makes two documents"
    (ada.id <> "" && bob.id <> "" && Pulse.get cards ada.id = Some ada && Pulse.get cards bob.id = Some bob);

  (* a document that the model does not read is skipped by each read, and that is said once *)
  let eggs n = ignore (Pulse.R.Collection.insert (Pulse.T.collection (Pulse.collection boxes)) (Bson.doc [ ("eggs", Bson.int n) ])) in
  List.iter eggs [ 6; 7; 12; 13 ];
  let read () = (List.length (Pulse.all boxes), List.length (Pulse.project boxes Box.([%fields eggs]) ()), Pulse.count boxes ()) in
  let found, said = hearing read in
  check "what the model does not read is skipped" (found = (2, 2, 4));
  check "and the log says so, once for all of a kind"
    (Hunt_unit.contains said "fennec: boxes" && Hunt_unit.contains said "eggs: comes in sixes" && List.length (String.split_on_char '\n' said) = 2);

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
  Pulse.publish newest ~access:ignore (Rows.of_ collection ~where:is_new ~sort:by_name_desc |> fun query limit -> query ~limit ());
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
  check "one collection has several publications"
    (List.mem "widgets.newest" (Pulse.R.publications ()));
  let refused name params =
    match Pulse.R.run_publication name ~user_id:None ~params ~on:ignore with
    | exception Fur.Invalid { reason; _ } -> Some reason
    | _ -> None
  in
  check "params that don't fit the codec are refused, and not taken for none or for all"
    (refused "widgets.newest" [ Bson.String "lots" ] = Some "These are not the params of widgets.newest. Reload the page.");
  let sends name = let several = ref 0 in (Pulse.R.run_publication name ~user_id:None ~params:[] ~on:(fun _ -> incr several)).stop (); !several in
  let publish name query = Pulse.publish (Publication.define name ~params:Sift.a0) ~access:ignore query in
  publish "widgets.some" (Rows.of_ collection ~limit:1);
  check "one of each name is as it should be" (Pulse.mistakes () = []);
  publish "widgets.some" (Rows.of_ collection ~limit:2);
  check "of two with one name the later one runs: a test sets the app up anew, and so does the console" (sends "widgets.some" = 2);
  check "but no server starts with them"
    (match Pulse.mistakes () with [ why ] -> Hunt_unit.contains why "two publications with the name \"widgets.some\"" | _ -> false);
  let sent n =
    let count = ref 0 in
    (Pulse.R.run_publication "widgets.newest" ~user_id:None ~params:[ Bson.Int n ] ~on:(fun _ -> incr count)).stop ();
    !count
  in
  check "whoever subscribes to none, or to fewer, does not get all" (List.map sent [ 1; 0; -1 ] = [ 1; 0; 0 ]);
  check "nor does a read" (Pulse.find collection ~limit:0 () = [] && Pulse.find collection ~limit:(-1) () = []);
  check "a negative skip skips nothing" (Pulse.find collection ~sort:by_name_desc ~skip:(-1) () = Pulse.find collection ~sort:by_name_desc ());

  (* a part of each document *)
  let den name score = Pulse.create dens { id = ""; name; score; secret = "a key"; visits = [ "ada"; "bob" ] } in
  let _low = den "low" 1. and _middle = den "middle" 5. and high = den "high" 9. in
  let best = Den.([%sort score desc]) in
  check "project reads only the fields that are asked for, in the order and the window of a find"
    (List.map (fun d -> (d#name, d#score)) (Pulse.project dens Den.card ~sort:best ~limit:2 ()) = [ ("high", 9.); ("middle", 5.) ]);

  (* a publication of some fields: nothing else goes over the socket or into the page *)
  let sent name =
    let live = ref [] in
    let on = function Fennec_pulse.Reactive.Added { id; fields; _ } -> live := (id, List.map fst fields) :: !live | _ -> () in
    (Pulse.R.run_publication name ~user_id:None ~params:[] ~on).stop ();
    let page =
      Fur.Data.with_context (fun () ->
          let client = Ddp_client.default () in
          ignore (Ddp_client.subscribe client ~name ());
          (Fur.peek ((Ddp_client.find [@alert "-deprecated"]) client "dens" ()), Fur.Data.to_script ()))
    in
    (List.sort compare !live, page)
  in
  let names_in document = List.sort compare (List.map fst (Bson.fields document)) in
  publish "dens.best" (fun () -> Rows.of_ dens ~sort:best ~limit:2 () |> Rows.fields Den.card);
  let live, (page, script) = sent "dens.best" in
  check "live, a publication with fields sends these" (List.map snd live = [ [ "name"; "score" ]; [ "name"; "score" ] ] && List.mem_assoc high.id live);
  check "so does the first page, with the ids" (List.map names_in page = [ [ "_id"; "name"; "score" ]; [ "_id"; "name"; "score" ] ]);
  check "and what is not sent is nowhere in it" (Hunt_unit.contains script "high" && not (Hunt_unit.contains script "a key"));
  publish "dens.visits" (fun () -> Rows.of_ dens () |> Rows.fields Den.([%fields slice visits 1]));
  let live, (page, _) = sent "dens.visits" in
  check "a part of a list alone does not bring the other fields along"
    (List.for_all (fun (_, fields) -> fields = [ "visits" ]) live && List.for_all (fun d -> names_in d = [ "_id"; "visits" ]) page
     && List.length live = 3 && List.length page = 3);

  let found = Pulse.project dens Den.([%fields name; matched visits]) ~where:Filter.[ has Den.Fields.visits "bob" ] () in
  check "of a list only what the query has found" (List.map (fun d -> d#visits) found = [ [ "bob" ]; [ "bob" ]; [ "bob" ] ]);

  (* a page is shown without a publication that fails, and its request says so in the log *)
  let page visible =
    let logged = ref [] in
    let request = Paw.Http.make_request ~meth:Paw.Http.GET ~path:"/" ~headers:[] () in
    let conn = Paw.Conn.request_access_log (Paw.Conn.make request) (fun a -> logged := (a.Paw.Access.status, a.meth, a.path) :: !logged) in
    let name = Printf.sprintf "dens.%d" (List.length (Pulse.R.publications ())) in
    Pulse.publish (Publication.define name ~params:Sift.a0) ~access:ignore ~visible (Rows.of_ dens);
    let ready = Fur.Data.with_context (fun () -> Paw.Conn.with_current conn (fun () -> Fur.peek (Ddp_client.subscribe (Ddp_client.default ()) ~name ()).ready)) in
    (ready, List.map (fun (status, meth, path) -> (status, meth, path = name)) !logged)
  in
  check "a publication that fails in the first page is in the log" (page (fun () () -> raise Not_found) = (false, [ (500, "SUB", true) ]));
  check "one that refuses is not" (page (fun () () -> raise (Fur.Forbidden "Members only")) = (false, []));
  check "and one that works neither" (page (fun () () -> []) = (true, []));

  (* who may, which of the rows, and how they look, for whoever asks; the page and the socket agree *)
  let above = Publication.define "dens.above" ~params:(Sift.also Sift.float Sift.a0) in
  let me () = match Fennec_accounts.Accounts.me () with Some user -> user | None -> raise (Fur.Forbidden "Sign in first") in
  Pulse.publish above
    ~access:(fun _ -> me ())
    ~visible:(fun _ user -> if user = "admin" then [] else Filter.[ has Den.Fields.visits user ])
    ~show:(fun _ user (den : Den.t) -> if user = "admin" then den else { den with secret = "" })
    (fun (least, ()) -> Rows.of_ dens ~where:Den.([%q score > least]) ~sort:best ());
  let of_socket user =
    let sent = ref [] in
    let field fields name = match List.assoc_opt name fields with Some (Bson.String text) -> text | _ -> "?" in
    let on = function Fennec_pulse.Reactive.Added { fields; _ } -> sent := (field fields "name", field fields "secret") :: !sent | _ -> () in
    match (Pulse.R.run_publication "dens.above" ~user_id:user ~params:[ Bson.float 2. ] ~on).stop () with
    | () -> Ok (List.sort compare !sent)
    | exception Fur.Forbidden why -> Error why
  in
  let of_page user =
    Fur.Data.with_context (fun () -> Pulse.as_caller user (fun () -> List.map (fun (den : Den.t) -> (den.name, den.secret)) (Fur.peek (Rows.live above (2., ()) (Rows.of_ dens ~sort:Den.([%sort name asc]) ())))))
  in
  let hidden = Pulse.create dens { id = ""; name = "hidden"; score = 7.; secret = "a key"; visits = [ "zoe" ] } in
  let all = [ ("hidden", "a key"); ("high", "a key"); ("middle", "a key") ] and adas = [ ("high", ""); ("middle", "") ] in
  check "somebody sees the rows that are theirs, as they may see them, and somebody else all" (of_socket (Some "ada") = Ok adas && of_socket (Some "admin") = Ok all);
  check "the first page has the same" (of_page (Some "ada") = adas && of_page (Some "admin") = all);
  check "who may not is told so, and gets a page without them" (of_socket None = Error "Sign in first" && of_page None = []);
  Pulse.delete dens hidden;

  (* the database adds up, the rows have a type *)
  let sums stages = Pulse.aggregate dens Sum.codec ~where:Den.([%q score < 9.]) stages in
  let by_goodness n = Bson.(doc [ ("$group", doc [ ("_id", doc [ ("$gte", array [ str "$score"; int 5 ]) ]); ("dens", n); ("score", doc [ ("$sum", str "$score") ]) ]) ]) in
  let in_order = Bson.(doc [ ("$sort", doc [ ("_id", int 1) ]) ]) in
  check "aggregate reads the rows of a pipeline over what matches"
    (sums [ by_goodness Bson.(doc [ ("$sum", int 1) ]); in_order ] = [ { Sum.good = false; dens = 1; score = 1. }; { good = true; dens = 1; score = 5. } ]);
  check "a row that is not as the codec says is a mistake that is told"
    (match sums [ by_goodness Bson.(doc [ ("$push", str "$name") ]) ] with exception Failure why -> Hunt_unit.contains why "dens" | _ -> false);

  Printf.printf "all facade data-verb tests passed\n%!"
