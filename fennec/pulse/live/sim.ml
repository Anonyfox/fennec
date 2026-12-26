(* The stub's write surface — Method.sim_writes over the client merge store. A method stub runs
   against THIS, never the server collections: inserts/updates land as the sim sub's field writes
   (top precedence — instant UI), removes tombstone via sim_hide, and the whole simulation rolls
   back to server truth with one sub_stopped when the method's [updated] arrives.

   Insert ids mint from the call's seed, per-collection ([Method.Seed.stream]), so the server's
   seeded handler mints the SAME ids and the optimistic doc converges with the real one (no
   duplicate-then-vanish). Caveat: convergence covers STRING id collections (the default); a MONGO
   (ObjectId) collection's server id differs, so its optimistic insert swaps once at reveal. Updates
   run the real Modifier engine over the current merged docs — the same semantics the server applies,
   to the extent the client has the docs. Pure (no browser dependency), so simulations are unit
   tested natively. *)

module MS = Merge_store

(* the TYPED optimistic insert: the stub validates with the SAME battery the server enforces —
   instant offline form errors with zero duplicated logic; an invalid value raises (caught by the
   stub-failure containment: logged, simulation skipped, the server still decides) *)
let insert_t (w : Method.sim_writes) (def : 'a Def.t) (v : 'a) : 'a =
  match Sift.encode_checked (Def.codec def) v with
  | Ok (Bson.Document kvs) ->
      let kvs = List.filter (function "_id", Bson.String "" -> false | _ -> true) kvs in
      let id = w.Method.insert (Def.name def) (Bson.Document kvs) in
      let stored = Bson.Document (("_id", Bson.String id) :: List.remove_assoc "_id" kvs) in
      Result.value (Sift.decode (Def.codec def) stored) ~default:v
  | Ok _ -> invalid_arg "Sim.insert_t: codec must encode a document"
  | Error es -> failwith ("invalid document: " ^ Sift.errors_to_string es)

let _doc_id where kvs =
  match List.assoc_opt "_id" kvs with
  | Some (Bson.String s) | Some (Bson.Object_id s) -> s
  | _ -> failwith (where ^ ": the value has no _id (read it from a query before saving/deleting)")

(* TYPED optimistic save: predict a full-document update by [_id] against the cache (the client mirror of
   the server's upsert by _id, with the same modifier). Validates with the same battery. A doc the cache doesn't hold is
   predicted as an insert under that id — as the server's save inserts one it doesn't store. *)
let save_t (w : Method.sim_writes) (def : 'a Def.t) (v : 'a) : 'a =
  match Sift.encode_checked (Def.codec def) v with
  | Ok encoded when Bson.get encoded "_id" = Some (Bson.String "") -> insert_t w def v
  | Ok (Bson.Document kvs as encoded) ->
      let id = _doc_id "Sim.save_t" kvs in
      let sel = Bson.Document [ ("_id", Bson.String id) ] in
      let modifier = Update.to_bson (Update.whole (Def.codec def) encoded) in
      if w.Method.update (Def.name def) sel modifier = 0 then ignore (w.Method.insert (Def.name def) (Bson.Document kvs));
      v
  | Ok _ -> invalid_arg "Sim.save_t: codec must encode a document"
  | Error es -> failwith ("invalid document: " ^ Sift.errors_to_string es)

(* TYPED optimistic delete: tombstone the doc by [_id] for the simulation (server truth restores on
   reveal). Takes the value (so the verb mirrors the server's [delete]); only its [_id] is used. *)
let remove_t (w : Method.sim_writes) (def : 'a Def.t) (v : 'a) : unit =
  match Sift.encode_checked (Def.codec def) v with
  | Ok (Bson.Document kvs) ->
      ignore (w.Method.remove (Def.name def) (Bson.Document [ ("_id", Bson.String (_doc_id "Sim.remove_t" kvs)) ]))
  | Ok _ -> invalid_arg "Sim.remove_t: codec must encode a document"
  | Error es -> failwith ("invalid document: " ^ Sift.errors_to_string es)

let writes (box : MS.t) ~sim ~seed : Method.sim_writes =
  MS.begin_sim box sim;
  let streams : (string, int -> int) Hashtbl.t = Hashtbl.create 4 in
  let rng coll =
    match Hashtbl.find_opt streams coll with
    | Some r -> r
    | None ->
        let r = Method.Seed.stream ~seed ~scope:coll in
        Hashtbl.replace streams coll r;
        r
  in
  let insert coll d =
    let kvs = Bson.fields d in
    let id =
      match List.assoc_opt "_id" kvs with
      | Some (Bson.String s) | Some (Bson.Object_id s) -> s
      | _ -> Query.Id.random_id ~rng:(rng coll) ()
    in
    let fields = List.filter (fun (k, _) -> k <> "_id") kvs in
    MS.added box ~sub:sim ~collection:coll ~id ~fields;
    id
  in
  let update coll sel modifier =
    let docs = MS.fetch box coll ~selector:sel () and modifier = Query.Modifier.plain modifier in
    Array.iter
      (fun old ->
        let id = Query.Diff.doc_id old in
        let nw = Query.Modifier.apply modifier old in
        let chg, cleared =
          Query.Diff.diff_fields
            ~old_doc:(Query.Diff.fields_without_id old)
            ~new_doc:(Query.Diff.fields_without_id nw)
        in
        if chg <> [] || cleared <> [] then
          MS.changed box ~sub:sim ~collection:coll ~id ~fields:chg ~cleared)
      docs;
    Array.length docs
  in
  let remove coll sel =
    let docs = MS.fetch box coll ~selector:sel () in
    Array.iter (fun d -> MS.sim_hide box ~sub:sim ~collection:coll ~id:(Query.Diff.doc_id d)) docs;
    Array.length docs
  in
  { Method.insert; update; remove }

let%test "Sim.writes: insert mints the seeded id, update runs the real modifier, remove hides" =
  let s = Merge_store.create () in
  Merge_store.added s ~sub:"real" ~collection:"tasks" ~id:"t1" ~fields:[ ("n", Bson.int 1) ];
  let w = writes s ~sim:"sim:m" ~seed:"seed1" in
  let id = w.Method.insert "tasks" (Bson.doc [ ("title", Bson.str "hello") ]) in
  (* the minted id is exactly the (seed, collection)-stream's prediction *)
  let predicted = Query.Id.random_id ~rng:(Method.Seed.stream ~seed:"seed1" ~scope:"tasks") () in
  let upd = w.Method.update "tasks" (Bson.doc [ ("_id", Bson.str "t1") ]) (Bson.doc [ ("$inc", Bson.doc [ ("n", Bson.int 41) ]) ]) in
  let n_now =
    match Merge_store.fetch s "tasks" ~selector:(Bson.doc [ ("_id", Bson.str "t1") ]) () with
    | [| d |] -> Bson.get d "n" = Some (Bson.Int 42)
    | _ -> false
  in
  let rm = w.Method.remove "tasks" (Bson.doc [ ("_id", Bson.str "t1") ]) in
  let gone = Array.length (Merge_store.fetch s "tasks" ~selector:(Bson.doc [ ("_id", Bson.str "t1") ]) ()) = 0 in
  id = predicted && upd = 1 && n_now && rm = 1 && gone
  && Array.length (Merge_store.fetch s "tasks" ()) = 1 (* the optimistic insert remains *)

let%test "stub replay: a persisted (name, params, seed) re-runs the stub with byte-identical ids" =
  let m =
    Method.define "replay_add" ~args:(Sift.a1 Sift.string) ~result:Sift.string
      ~stub:(fun sim title -> ignore (sim.Method.insert "tasks" (Bson.doc [ ("title", Bson.str title) ])))
  in
  ignore m;
  let s = Merge_store.create () in
  (match Method.stub_replay "replay_add" with
  | Some replay -> replay [ Bson.str "hello" ] (writes s ~sim:"sim:r" ~seed:"sd")
  | None -> ());
  let predicted = Query.Id.random_id ~rng:(Method.Seed.stream ~seed:"sd" ~scope:"tasks") () in
  match Merge_store.fetch s "tasks" () with
  | [| d |] -> Bson.get d "_id" = Some (Bson.String predicted) && Bson.get d "title" = Some (Bson.String "hello")
  | _ -> false

(* ── the TYPED client boundary: live typed reads (skip policy) + typed validating stubs ── *)
type%fixture item = { id : string; label : string }

let%fixture item_def () =
  Def.v "items_t"
    Sift.(
      seal
        (record (fun id label -> { id; label })
        |> field doc_id (fun x -> x.id)
        |> field (req "label" (min_len 2 string)) (fun x -> x.label)))

let%test "find_c: typed live signal decodes the cache, skips foreign garbage, recomputes reactively" =
  let lv = Live.create () in
  let r = Live.find_c lv (item_def ()) () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"1" ~fields:[ ("label", Bson.str "Alpha") ];
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"junk" ~fields:[ ("label", Bson.int 9) ];
  (match Fur.peek r with [ { id = "1"; label = "Alpha" } ] -> true | _ -> false)
  && (Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"2" ~fields:[ ("label", Bson.str "Beta") ];
      List.length (Fur.peek r) = 2)

(* the TYPED path is the replacement for the deprecated raw [Live.find]: [find_c ~where:[…]] takes a
   typed Filter.t clause list and STILL returns the typed [item array]. And [Filter.raw bson] — the
   sanctioned escape the deprecation message points to — threads a hand-built selector through that same
   typed channel WITHOUT giving up the typed result (unlike the deprecated raw find's [Bson.t array]).
   [Filter] is the top-level module of the (wrapped-false) fennec.pulse.sift lib — the same way
   live.ml references it. *)
let%fixture item_label () = Sift.req "label" Sift.string

let%test "find_c ~where: the typed Filter clause filters AND keeps the typed result" =
  let lv = Live.create () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"1" ~fields:[ ("label", Bson.str "Alpha") ];
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"2" ~fields:[ ("label", Bson.str "Beta") ];
  let only_beta = Live.find_c lv (item_def ()) ~where:[ Filter.eq (item_label ()) "Beta" ] () in
  (* the result is [item array] (typed records), filtered to the one matching doc *)
  match Fur.peek only_beta with [ { id = "2"; label = "Beta" } ] -> true | _ -> false

let%test "find_c ~where:[Filter.raw …]: the sanctioned escape keeps the result typed" =
  let lv = Live.create () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"1" ~fields:[ ("label", Bson.str "Alpha") ];
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"2" ~fields:[ ("label", Bson.str "Beta") ];
  (* a hand-built Bson selector wrapped by Filter.raw — the blessed escape, threaded through find_c *)
  let raw = Filter.raw (Bson.doc [ ("label", Bson.str "Alpha") ]) in
  let r = Live.find_c lv (item_def ()) ~where:[ raw ] () in
  match Fur.peek r with [ { id = "1"; label = "Alpha" } ] -> true | _ -> false

let%test "Sim.insert_t: validates with the server's checks; valid values mint the seeded id" =
  let s = Merge_store.create () in
  let w = writes s ~sim:"sim:t" ~seed:"sd" in
  (match insert_t w (item_def ()) { id = ""; label = "x" } with
  | exception Failure m -> String.length m > 0 (* the stub-failure containment will log this *)
  | _ -> false)
  && (let { id; _ } = insert_t w (item_def ()) { id = ""; label = "Good" } in
      let predicted = Query.Id.random_id ~rng:(Method.Seed.stream ~seed:"sd" ~scope:"items_t") () in
      id = predicted
      && match Fur.peek (Live.find_c (Live.create ()) (item_def ()) ()) with [] -> true | _ -> false)

let%test "Sim.save_t: a doc the cache holds is updated; one it doesn't is predicted as an insert under its id" =
  let lv = Live.create () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"1" ~fields:[ ("label", Bson.str "Alpha") ];
  let w = writes (Live.store lv) ~sim:"sim:s" ~seed:"ss" in
  let save v = ignore (save_t w (item_def ()) v) in
  save { id = "1"; label = "Alpha2" };
  save { id = "k9"; label = "Kept" };
  let by id = List.find_opt (fun (x : item) -> x.id = id) (Live.read_now lv (item_def ()) ()) in
  (match by "1" with Some x -> x.label = "Alpha2" | None -> false)
  && (match by "k9" with Some x -> x.label = "Kept" | None -> false)
  && List.length (Live.read_now lv (item_def ()) ()) = 2

let%test "Sim.save_t: values without an id are new ones, each with its own, as on the server" =
  let lv = Live.create () in
  let w = writes (Live.store lv) ~sim:"sim:n" ~seed:"sn" in
  let saved = List.map (fun label -> save_t w (item_def ()) { id = ""; label }) [ "Alpha"; "Beta" ] in
  let sorted = List.sort compare in
  sorted (Live.read_now lv (item_def ()) ()) = sorted saved && not (List.exists (fun (v : item) -> v.id = "") saved)

type%fixture den = { id : string; foxes : string list; note : string option }

let%test "Sim.save_t: what the value has no more is gone at once, as it will be on the server" =
  let codec =
    Sift.(seal (record (fun id foxes note -> { id; foxes; note })
      |> field doc_id (fun d -> d.id) |> field (opt_list "foxes" string) (fun d -> d.foxes) |> field (opt "note" string) (fun d -> d.note)))
  in
  let dens = Def.v "dens_t" codec and lv = Live.create () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"dens_t" ~id:"1" ~fields:[ ("foxes", Bson.array [ Bson.str "kit" ]); ("note", Bson.str "warm") ];
  ignore ((save_t (writes (Live.store lv) ~sim:"sim:d" ~seed:"sd")) dens { id = "1"; foxes = []; note = None });
  Live.read_now lv dens () = [ { id = "1"; foxes = []; note = None } ]

(* an optimistic slot READS what the server body reads, and must see its OWN predicted writes — "find
   the room, bump it" — or it predicts from a stale world (pre-fix, any read in a slot was refused) *)
let%test "read_now: a one-shot typed read of the cache, the sim's own writes included" =
  let lv = Live.create () in
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"1" ~fields:[ ("label", Bson.str "Alpha") ];
  Merge_store.added (Live.store lv) ~sub:"a" ~collection:"items_t" ~id:"junk" ~fields:[ ("label", Bson.int 9) ];
  let before = Live.read_now lv (item_def ()) () in
  let w = writes (Live.store lv) ~sim:"sim:r" ~seed:"sr" in
  let beta = insert_t w (item_def ()) { id = ""; label = "Beta" } in
  let after = Live.read_now lv (item_def ()) ~where:[ Filter.eq (item_label ()) "Beta" ] () in
  (match before with [ { id = "1"; label = "Alpha" } ] -> true | _ -> false)
  && after = [ beta ] && beta.label = "Beta"
  && List.length (Live.read_now lv (item_def ()) ~limit:1 ()) = 1
  && Live.read_now lv (item_def ()) ~limit:0 () = [] && Live.read_now lv (item_def ()) ~limit:(-1) () = []
  && List.length (Live.read_now lv (item_def ()) ~skip:(-1) ()) = 2

let%test "server-wins: a REJECTED method reverts the WHOLE simulation (insert + update + delete) exactly" =
  let s = Merge_store.create () in
  Merge_store.added s ~sub:"real" ~collection:"c" ~id:"a" ~fields:[ ("v", Bson.int 1) ];
  Merge_store.added s ~sub:"real" ~collection:"c" ~id:"b" ~fields:[ ("v", Bson.int 2) ];
  let w = writes s ~sim:"sim:m" ~seed:"sx" in
  ignore (w.Method.insert "c" (Bson.doc [ ("v", Bson.int 3) ]));
  ignore (w.Method.update "c" (Bson.doc [ ("_id", Bson.str "a") ]) (Bson.doc [ ("$set", Bson.doc [ ("v", Bson.int 99) ]) ]));
  ignore (w.Method.remove "c" (Bson.doc [ ("_id", Bson.str "b") ]));
  let during =
    let docs = Merge_store.fetch s "c" () in
    Array.length docs = 2 (* a (modified) + the optimistic insert; b hidden *)
  in
  (* the server rejected: error Result + updated, ZERO server writes → drop the sim *)
  Merge_store.sub_stopped s "sim:m";
  let after = Merge_store.fetch s "c" ~sort:(Bson.doc [ ("v", Bson.int 1) ]) () in
  during && Array.length after = 2
  && Bson.get after.(0) "v" = Some (Bson.Int 1)
  && Bson.get after.(1) "v" = Some (Bson.Int 2) (* byte-exact original state: a=1 back, b restored, ghost gone *)
