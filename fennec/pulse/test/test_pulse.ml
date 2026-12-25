(* The Meteor feature suite, run against the in-memory reactive instance. CRUD, query options,
   projection, upsert, idGeneration, document transform, the observe engine, publications,
   methods (the one blessed client write path), ObjectID, and EJSON — the surface a reactive app
   builds on. Publications use unique names per test (the registry is module-global). *)

open Fennec_pulse
module Backend = Burrow_core.Backend
module R = Reactive.Mini
module C = R.Collection
module B = Bson

let doc kvs = B.Document kvs
let i = B.int
let geti d k = match B.get d k with Some (B.Int n) -> Some n | _ -> None
let coll ?id_generation ?transform name = C.create ?id_generation ?transform ~name (Minimongo.create ())

(* ── CRUD ── *)
let%test "insert returns an _id; count; find_one" =
  let t = coll "tasks" in
  let id = C.insert t (doc [ ("n", i 1) ]) in
  String.length id > 0
  && C.count t () = 1
  && (match C.find_one t ~selector:(doc [ ("_id", B.String id) ]) () with
      | Some d -> geti d "n" = Some 1
      | None -> false)
let%test "update is applied" =
  let t = coll "u" in
  let id = C.insert t (doc [ ("n", i 1) ]) in
  let _ = C.update t (doc [ ("_id", B.String id) ]) (doc [ ("$set", doc [ ("n", i 2) ]) ]) in
  (match C.find_one t ~selector:(doc [ ("_id", B.String id) ]) () with
   | Some d -> geti d "n" = Some 2
   | None -> false)

(* ── query options ── *)
let%test "sort + skip + limit window" =
  let t = coll "s" in
  List.iter (fun n -> ignore (C.insert t (doc [ ("n", i n) ]))) [ 30; 10; 20 ];
  List.filter_map (fun d -> geti d "n") (C.fetch (C.find t ~sort:(doc [ ("n", i 1) ]) ~skip:1 ~limit:1 ()))
  = [ 20 ]
let%test "projection keeps a field, drops the rest" =
  let t = coll "p" in
  let id = C.insert t (doc [ ("n", i 1); ("secret", B.String "x") ]) in
  match C.fetch (C.find t ~selector:(doc [ ("_id", B.String id) ]) ~fields:(doc [ ("n", i 1) ]) ()) with
  | [ d ] -> geti d "n" = Some 1 && B.get d "secret" = None
  | _ -> false

(* ── upsert / idGeneration / transform ── *)
let%test "upsert reports number_affected and inserted_id" =
  let r = C.upsert (coll "up") (doc [ ("room", i 5) ]) (doc [ ("$set", doc [ ("hit", B.Bool true) ]) ]) in
  r.C.number_affected = 1 && r.C.inserted_id <> None
let%test "what an upsert inserts has an id as any other document, by which it is found" =
  let is_found ?id_generation in_db =
    let t = coll ?id_generation "up_id" in
    let room n = doc [ ("room", i n) ] and hit n = doc [ ("$set", doc [ ("hit", i n) ]); ("$setOnInsert", doc [ ("new", B.Bool true) ]) ] in
    let first = C.upsert t (room 5) (hit 1) in
    let again = C.upsert t (room 5) (hit 2) in
    let id = Option.get first.C.inserted_id in
    again.C.number_affected = 1 && again.C.inserted_id = None
    && Option.map (fun d -> List.sort compare (B.fields d)) (C.find_one t ~selector:(doc [ ("_id", in_db id) ]) ())
       = Some [ ("_id", in_db id); ("hit", i 2); ("new", B.Bool true); ("room", i 5) ]
  in
  is_found (fun id -> B.String id) && is_found ~id_generation:R.MONGO (fun id -> B.Object_id id)
let%test "an upsert whose selector names the id, or whose change does, takes that one" =
  let t = coll "up_named" in
  let made sel m = (C.upsert t sel m).C.inserted_id in
  let seen = doc [ ("$set", doc [ ("seen", B.Bool true) ]) ] and equal id = doc [ ("_id", doc [ ("$eq", B.str id) ]) ] in
  made (doc [ ("_id", B.str "a") ]) seen = Some "a"
  && made (doc [ ("n", i 2) ]) (doc [ ("$setOnInsert", doc [ ("_id", B.str "b") ]) ]) = Some "b"
  && made (equal "c") seen = Some "c"
  && made (doc [ ("$and", B.array [ doc [ ("n", i 4) ]; equal "d" ]) ]) seen = Some "d"
  && made (doc [ ("n", i 5) ]) (doc [ ("_id", B.str "e"); ("n", i 5) ]) = Some "e"
  && C.count t () = 5
let%test "an upsert that changes nothing has found its documents all the same" =
  let t = coll "up_same" in
  let ids = C.insert_many t [ doc [ ("room", i 5) ]; doc [ ("room", i 5); ("_id", B.str "mine") ] ] in
  let again = C.upsert t ~multi:true (doc [ ("room", i 5) ]) (doc [ ("$set", doc [ ("room", i 5) ]) ]) in
  List.nth ids 1 = "mine" && again = { C.number_affected = 2; inserted_id = None }
  && List.sort compare (List.map Query.Diff.doc_id (C.fetch (C.find t ()))) = List.sort compare ids
let%test "STRING idGeneration mints a 17-char _id" =
  String.length (C.insert (coll "sc") (doc [ ("a", i 1) ])) = 17
let%test "MONGO idGeneration mints a 24-hex _id" =
  String.length (C.insert (coll ~id_generation:R.MONGO "mc") (doc [ ("a", i 1) ])) = 24
let%test "collection transform applies; per-cursor transform:None disables it" =
  let tag = function B.Document kvs -> B.Document (("seen", B.Bool true) :: kvs) | x -> x in
  let t = coll ~transform:tag "tc" in
  let _ = C.insert t (doc [ ("a", i 1) ]) in
  (match C.find_one t () with Some d -> B.get d "seen" = Some (B.Bool true) | None -> false)
  && (match C.fetch (C.find t ~transform:C.Disable ()) with d :: _ -> B.get d "seen" = None | [] -> false)

(* ── observe ── *)
let%test "observe_changes: added, changed, removed-on-move-out" =
  let t = coll "oc" in
  let _ = C.insert t (doc [ ("_id", B.String "k"); ("room", i 1); ("v", i 1) ]) in
  let log = ref [] in
  let h =
    C.observe_changes
      (C.find t ~selector:(doc [ ("room", i 1) ]) ())
      ~added:(fun id _ -> log := ("add:" ^ id) :: !log)
      ~changed:(fun id _ _ -> log := ("chg:" ^ id) :: !log)
      ~removed:(fun id -> log := ("rem:" ^ id) :: !log) ()
  in
  let initial = !log = [ "add:k" ] in
  let _ = C.update t (doc [ ("_id", B.String "k") ]) (doc [ ("$set", doc [ ("v", i 2) ]) ]) in
  let changed = match !log with x :: _ -> x = "chg:k" | _ -> false in
  let _ = C.update t (doc [ ("_id", B.String "k") ]) (doc [ ("$set", doc [ ("room", i 9) ]) ]) in
  let removed = match !log with x :: _ -> x = "rem:k" | _ -> false in
  h.stop ();
  initial && changed && removed

(* ── publications ── *)

(* what a client has of a publication, and what ends its subscription *)
let client ?(user_id = None) ?(params = []) name =
  let docs = Hashtbl.create 8 in
  let on = function
    | Reactive.Added { id; fields; _ } -> Hashtbl.replace docs id fields
    | Changed { id; fields; cleared; _ } ->
        let kept = List.filter (fun (name, _) -> not (List.mem name cleared || List.mem_assoc name fields)) (Hashtbl.find docs id) in
        Hashtbl.replace docs id (kept @ fields)
    | Removed { id; _ } -> Hashtbl.remove docs id
  in
  (docs, R.run_publication name ~user_id ~params ~on)

let ids docs = List.sort compare (List.of_seq (Hashtbl.to_seq_keys docs))

let%test "a publication sends what is there, and then what comes" =
  let feed = coll "feed" in
  let add id = ignore (C.insert feed (doc [ ("_id", B.str id) ])) in
  add "a";
  R.publish "feed_pub" (fun _ -> R.Cursor (R.cursor feed ()));
  let docs, live = client "feed_pub" in
  let begun = ids docs in
  add "b";
  live.stop ();
  add "c";
  begun = [ "a" ] && ids docs = [ "a"; "b" ]

let%test "publish projection hides a field, including after a live update" =
  let pf = coll "pf" in
  let id = C.insert pf (doc [ ("n", i 1); ("hush", B.String "x") ]) in
  R.publish "pf_pub" (fun _ -> R.Cursor (R.cursor pf ~fields:(doc [ ("n", i 1) ]) ()));
  let docs, live = client "pf_pub" in
  let begun = Hashtbl.find docs id in
  ignore (C.update pf (doc [ ("_id", B.String id) ]) (doc [ ("$set", doc [ ("hush", B.String "y"); ("n", i 2) ]) ]));
  live.stop ();
  begun = [ ("n", i 1) ] && Hashtbl.find docs id = [ ("n", i 2) ]

(* ── methods (THE client write path — no allow/deny in fennec, by decree) / ObjectID / EJSON ── *)
let%test "call runs a registered method" =
  R.methods [ ("sum", fun _ args -> match args with [ B.Int a; B.Int b ] -> B.Int (a + b) | _ -> B.Null) ];
  R.call "sum" [ B.Int 2; B.Int 3 ] = B.Int 5

let%test "methods: the invocation carries user_id and can rebind it via set_user_id" =
  R.methods
    [ ("whoami", fun inv _ -> (match inv.R.user_id with Some u -> B.str u | None -> B.Null));
      ("login", fun inv _ -> inv.R.set_user_id (Some "alice"); B.Bool true) ];
  let rebound = ref None in
  let anon = R.call "whoami" [] = B.Null in
  let as_user = R.apply ~user_id:(Some "u1") "whoami" [] = B.str "u1" in
  let _ = R.apply ~set_user_id:(fun ?login_session:_ u -> rebound := u) "login" [] in
  anon && as_user && !rebound = Some "alice"
(* ── the typed method layer: one shared value; the codec IS the validation ── *)

let%test "typed methods: handle decodes args + encodes result; a malformed call is a 400 BEFORE the handler" =
  let m = Method.define "typed_sum" ~args:(Sift.a2 Sift.int Sift.int) ~result:Sift.int in
  let ran = ref 0 in
  R.handle m (fun _ (a, b) ->
      incr ran;
      a + b);
  let ok = R.call "typed_sum" [ B.int 2; B.int 40 ] = B.Int 42 in
  let bad = try ignore (R.call "typed_sum" [ B.str "x" ]); None with R.Error { code; _ } -> Some code in
  ok && bad = Some "400" && !ran = 1

let%test "codec: roundtrips, EJSON float-ints, decode errors carry the shape" =
  let open Sift in
  (match decode (list int) (to_bson (list int) [ 1; 2; 3 ]) with Ok [ 1; 2; 3 ] -> true | _ -> false)
  && (match decode (option string) Bson.Null with Ok None -> true | _ -> false)
  && (match decode int (Bson.Float 7.0) with Ok 7 -> true | _ -> false)
  && (match decode string (Bson.Int 3) with Error es -> errors_to_string es = "expected string, got int" | Ok _ -> false)
  && (match decode_args (a2 int bool) [ B.int 1 ] with Error _ -> true | Ok _ -> false)

let%test "codec: record codecs (obj2 + req/opt) roundtrip; errors name the field; None omits the key" =
  let c =
    Sift.(
      obj2 (req "title" string) (opt "note" string)
        ~make:(fun title note -> (title, note))
        ~split:Fun.id)
  in
  (match Sift.decode c (Sift.to_bson c ("a", Some "n")) with Ok ("a", Some "n") -> true | _ -> false)
  && (match Sift.to_bson c ("a", None) with Bson.Document [ ("title", _) ] -> true | _ -> false)
  && (match Sift.decode c (B.doc [ ("title", B.str "x") ]) with Ok ("x", None) -> true | _ -> false)
  && (match Sift.decode c (B.doc [ ("note", B.str "n") ]) with
     | Error es -> Sift.errors_to_string es = "title: is required"
     | Ok _ -> false)

let%test "seed streams: same (seed, scope) mints the SAME ids both sides; another scope diverges" =
  let s1 = Method.Seed.stream ~seed:"abc" ~scope:"tasks" in
  let s2 = Method.Seed.stream ~seed:"abc" ~scope:"tasks" in
  let s3 = Method.Seed.stream ~seed:"abc" ~scope:"other" in
  let id_of s = Query.Id.random_id ~rng:s () in
  let a = id_of s1 and b = id_of s2 and c = id_of s3 in
  a = b && a <> c && id_of s1 = id_of s2 (* the streams stay in lockstep, not just their head *)

let%test "ObjectID make / validate / reject" =
  let o = R.ObjectID.make () in
  String.length (R.ObjectID.to_hex_string o) = 24
  && R.ObjectID.make ~hex:o () = o
  && not (R.ObjectID.is_valid "nope")
let%test "EJSON clone + key-order-insensitive equals" =
  let v = doc [ ("a", i 1); ("b", B.Array [ i 1; i 2 ]) ] in
  R.EJSON.equals (R.EJSON.clone v) v
  && R.EJSON.equals (doc [ ("a", i 1); ("b", i 2) ]) (doc [ ("b", i 2); ("a", i 1) ])

(* ── parameterized publications: the publication closure receives the subscription's params ── *)
let%test "a publication receives its subscription params (parameterized cursor)" =
  let posts = coll "posts_param" in
  let _ = C.insert posts (doc [ ("room", i 1); ("t", B.String "a") ]) in
  let _ = C.insert posts (doc [ ("room", i 2); ("t", B.String "b") ]) in
  R.publish "byroom" (fun pub ->
      match pub.R.params with
      | [ Bson.Document [ ("room", r) ] ] -> R.Cursor (R.cursor posts ~selector:(doc [ ("room", r) ]) ())
      | _ -> R.Cursor (R.cursor posts ()));
  (* run with room=1: only the room-1 doc is replayed as an Added beat *)
  let seen = ref [] in
  let h =
    R.run_publication "byroom" ~user_id:None ~params:[ Bson.Document [ ("room", i 1) ] ]
      ~on:(function Reactive.Added { fields; _ } -> seen := fields :: !seen | _ -> ())
  in
  h.stop ();
  match !seen with [ fields ] -> List.assoc_opt "room" fields = Some (B.Int 1) | _ -> false

let%test "a publication receives the native Accounts user_id" =
  let owned = coll "owned_by_user" in
  ignore (C.insert owned (doc [ ("owner", B.String "u1"); ("label", B.String "mine") ]));
  ignore (C.insert owned (doc [ ("owner", B.String "u2"); ("label", B.String "theirs") ]));
  R.publish "owned_by_me" (fun pub ->
      match pub.R.user_id with
      | None -> R.Cursors []
      | Some user_id -> R.Cursor (C.find owned ~selector:(doc [ ("owner", B.String user_id) ]) ()));
  let seen = ref [] in
  let h =
    R.run_publication "owned_by_me" ~user_id:(Some "u1") ~params:[]
      ~on:(function
        | Reactive.Added { fields; _ } -> (
          match List.assoc_opt "label" fields with Some (B.String label) -> seen := label :: !seen | _ -> ())
        | _ -> ())
  in
  h.stop ();
  let seen_anon = ref [] in
  let h =
    R.run_publication "owned_by_me" ~user_id:None ~params:[]
      ~on:(function
        | Reactive.Added { fields; _ } -> seen_anon := fields :: !seen_anon
        | _ -> ())
  in
  h.stop ();
  !seen = [ "mine" ] && !seen_anon = []

(* ── many who observe the same ── *)
let%test "each subscription to the same query hears of a write, a late one of what is there, and one that ends leaves the others" =
  let c = coll "same" in
  let add id = ignore (C.insert c (doc [ ("_id", B.str id) ])) in
  R.publish "same_p" (fun _ -> R.Cursor (C.find c ()));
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
    (fun (id, at, rank, name) -> ignore (C.insert c (doc [ ("_id", B.str id); ("at", B.float at); ("rank", i rank); ("name", B.str name) ])))
    [ ("early", 1766563300.25, 2, "a"); ("late", 1766563300.75, 1, quoted) ];
  let show query =
    R.publish "near_p" (fun _ -> R.Cursor query);
    let docs, live = client "near_p" in
    (live, ids docs)
  in
  let since at = C.find c ~selector:(doc [ ("at", doc [ ("$gte", B.float at) ]) ]) () in
  let first_by fields = C.find c ~sort:(doc (List.map (fun f -> (f, i 1)) fields)) ~limit:1 () in
  let named fields = C.find c ~selector:(doc (List.map (fun (f, v) -> (f, B.str v)) fields)) () in
  let shown =
    List.map show
      [ since 1766563300.; since 1766563300.5; first_by [ "at"; "rank" ]; first_by [ "rank"; "at" ]; named [ ("name", "b"); ("r", "c") ]; named [ ("name", quoted) ] ]
  in
  List.iter (fun ((h : Reactive.live_handle), _) -> h.stop ()) shown;
  List.map snd shown = [ [ "early"; "late" ]; [ "late" ]; [ "early" ]; [ "late" ]; []; [ "late" ] ]

(* A database that tells later, when it is let go. *)
module Later = struct
  include Burrow_core.Memory

  let on_their_way = ref []
  let fence _ f = on_their_way := f :: !on_their_way
  let let_go () = match !on_their_way with f :: rest -> on_their_way := rest; f () | [] -> ()
end

let%test "a fence waits for each collection that somebody observes, and for no other" =
  let module R = Reactive.Make (Later) in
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
  Later.let_go ();
  let one = !opened = 1 in
  Later.let_go ();
  let both = !opened = 2 in
  a.stop ();
  b.stop ();
  fence ();
  nobody && one && both && !opened = 3

let%test "a publication of which one part fails leaves none of the others behind" =
  let module R = Reactive.Make (Later) in
  let part fields = R.cursor (R.Collection.create (Minimongo.create ())) ~fields () in
  let refused = doc [ ("a", i 1); ("b", i 0) ] in
  R.publish "parts" (fun _ -> R.Cursors [ part (doc []); part refused ]);
  let opened = ref false in
  match R.run_publication "parts" ~user_id:None ~params:[] ~on:ignore with
  | _ -> false
  | exception Burrow_core.Refused.Refused _ -> R.fence (fun () -> opened := true); !opened

let%test "collections: two anonymous collections get distinct synthetic names (no \"\" wire collision)" =
  let a = C.create (Minimongo.create ()) and b = C.create (Minimongo.create ()) in
  let na = C.name a and nb = C.name b in
  na <> nb && na <> "" && nb <> ""

let%test "whoever subscribes in another domain while there are writes sees all of them" =
  let c = coll "storm" in
  for k = 0 to 19 do
    ignore (C.insert c (doc [ ("_id", B.str (string_of_int k)) ]))
  done;
  R.publish "storm_p" (fun _ -> R.Cursor (C.find c ()));
  let writing = Atomic.make true in
  let writer =
    Domain.spawn (fun () ->
        for k = 20 to 119 do
          ignore (C.insert c (doc [ ("_id", B.str (string_of_int k)) ]))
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
              R.run_publication "storm_p" ~user_id:None ~params:[]
                ~on:(function
                  | Reactive.Added { id; _ } -> Hashtbl.replace seen id ()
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
  let _ = C.insert c (doc [ ("_id", B.str "x"); ("r", i 1) ]) in
  let _ = C.insert c (doc [ ("_id", B.str "y"); ("r", i 2) ]) in
  let _ = C.insert c (doc [ ("_id", B.str "z"); ("r", i 3) ]) in
  let moved = ref None and chg_at = ref (-1) in
  let h =
    C.observe (C.find c ~sort:(doc [ ("r", i 1) ]) ())
      ~moved_to:(fun _ from to_ _ -> moved := Some (from, to_))
      ~changed_at:(fun _ _ idx -> chg_at := idx)
      ()
  in
  (* z's sort key drops to the front: order x,y,z → z,x,y — z moves index 2 → 0 *)
  ignore (C.update c (doc [ ("_id", B.str "z") ]) (doc [ ("$set", doc [ ("r", i 0) ]) ]));
  h.stop ();
  !moved = Some (2, 0) && !chg_at = 0

let%test "observe tells what becomes of the documents in its window, and fetches nothing for it" =
  let module Unread = struct
    include Burrow_core.Memory
    let find _ _ = failwith "fetched"
  end in
  let module R = Reactive.Make (Unread) in
  let module C = R.Collection in
  let c = C.create ~transform:(fun d -> B.doc [ ("name", Option.value (B.get d "_id") ~default:B.Null); ("n", Option.value (B.get d "n") ~default:B.Null) ]) (Minimongo.create ()) in
  let put id n = ignore (C.update c ~upsert:true (doc [ ("_id", B.str id) ]) (doc [ ("$set", doc [ ("n", i n) ]) ])) in
  List.iter2 put [ "a"; "b"; "c" ] [ 1; 2; 3 ];
  let told = ref [] in
  let say what d = told := (what, B.get_string d "name", B.get_int d "n") :: !told in
  let h =
    C.observe (C.find c ~sort:(doc [ ("n", i 1) ]) ~limit:2 ())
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
  let module R = Reactive.Make (Counted) in
  let module C = R.Collection in
  let named d = match B.get_string d "_id" with Some id -> B.doc [ ("name", B.str ("den " ^ id)) ] | None -> d in
  let c = C.create ~transform:named (Minimongo.create ()) in
  let add id = ignore (C.insert c (doc [ ("_id", B.str id) ])) in
  List.iter add [ "a"; "c"; "d" ];
  let told = ref [] and changed = ref 0 in
  let h =
    C.observe (C.find c ~sort:(doc [ ("_id", i 1) ]) ()) ()
      ~added_at:(fun d at _ -> told := (B.get_string d "name", at) :: !told; if at = 0 then add "b")
      ~changed_at:(fun _ _ _ -> incr changed)
  in
  let begun = !finds in
  add "e";
  ignore (C.update c ~multi:true (doc []) (doc [ ("$set", doc [ ("n", i 1) ]) ]));
  h.stop ();
  List.rev !told = [ (Some "den a", 0); (Some "den c", 1); (Some "den d", 2); (Some "den b", 1); (Some "den e", 4) ]
  && !changed = 5 && begun = 2 && !finds = 4

let%test "publication: a sorted+limited cursor maintains its top-N over the wire (window, not a leak)" =
  let c = coll "win_pub" in
  let add id s = ignore (C.insert c (doc [ ("_id", B.str id); ("score", i s) ])) in
  add "a" 30; add "b" 20; add "k" 10;
  R.publish "win_p" (fun _ -> R.Cursor (C.find c ~sort:(doc [ ("score", i (-1)) ]) ~limit:2 ()));
  let live = Hashtbl.create 8 in
  let s =
    R.run_publication "win_p" ~user_id:None ~params:[]
      ~on:(function
        | Reactive.Added { id; _ } -> Hashtbl.replace live id ()
        | Reactive.Removed { id; _ } -> Hashtbl.remove live id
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
  let add id room = ignore (C.insert c (doc [ ("_id", B.str id); ("room", B.str room) ])) in
  List.iter (fun id -> add id "den") [ "a"; "b"; "c" ];
  R.publish "total_p" (fun _ -> R.With_total ("total_p|", C.find c ~selector:(doc [ ("room", B.str "den") ]) ~limit:2 ()));
  let told = ref [] and shown = ref 0 in
  let on = function
    | Reactive.(Added { collection; fields; _ } | Changed { collection; fields; _ }) when collection = Publication.totals ->
        told := Publication.total_of (B.Document fields) :: !told
    | Reactive.Added _ -> incr shown
    | _ -> ()
  in
  let live = R.run_publication "total_p" ~user_id:None ~params:[] ~on in
  add "d" "den"; add "e" "burrow";
  ignore (C.remove c (doc [ ("_id", B.str "d") ]));
  live.stop ();
  add "f" "den";
  !shown = 2 && List.rev !told = [ 3; 4; 3 ]

let%test "a publication of nothing sends nothing" =
  R.publish "empty_p" (fun _ -> R.Cursors []);
  let docs, live = client "empty_p" in
  live.stop ();
  ids docs = []

(* ── the TYPED collection runtime: validating writes, skip-policy reads, Filter/M end to end ── *)
module T = Fennec_pulse.Typed.Make (R)

type task = { id : string; title : string; done_ : bool; tags : string list }

let f_id = Sift.doc_id
let f_title = Sift.(req "title" (min_len 3 (trim string)))
let f_done = Sift.(req "done" bool)
let f_tags = Sift.(opt_list "tags" (slug string))

let task_codec =
  Sift.(
    seal
      (record (fun id title done_ tags -> { id; title; done_; tags })
      |> field f_id (fun t -> t.id)
      |> field f_title (fun t -> t.title)
      |> field f_done (fun t -> t.done_)
      |> field f_tags (fun t -> t.tags)))

let task_def = Def.v "ttasks" task_codec ~indexes:[ Index.asc f_done ]

let%test "typed: insert validates (Invalid collects); find round-trips; Filter/M compile to real queries" =
  let h = T.attach task_def (Minimongo.create ()) in
  let id1 = T.insert h { id = ""; title = "  Buy milk "; done_ = false; tags = [ "errand" ] } in
  let _ = T.insert h { id = ""; title = "Walk dog"; done_ = true; tags = [] } in
  (match T.insert h { id = ""; title = "x"; done_ = false; tags = [ "Bad Tag" ] } with
  | exception T.Invalid es -> List.length es = 2 (* short title AND non-slug tag — both collected *)
  | _ -> false)
  && (match T.find h ~where:Filter.[ eq f_done false ] () with
     | [ t ] -> t.title = "Buy milk" (* the trim normalizer ran on the write *) && t.id = id1
     | _ -> false)
  && (match T.find h ~where:[ Filter.has f_tags "errand" ] () with [ t ] -> t.id = id1 | _ -> false)
  && T.count h () = 2
  && (T.update h ~where:Filter.[ eq f_id id1 ] Update.(all [ set f_done true; push f_tags "today" ]) = 1
     && match T.find_one h ~where:Filter.[ eq f_id id1 ] () with
        | Some t -> t.done_ && t.tags = [ "errand"; "today" ]
        | None -> false)
  && T.remove h ~where:Filter.[ eq f_done true ] = 2

let%test "typed: the skip policy — legacy garbage is skipped by find, surfaced by find_results" =
  let backend = Minimongo.create () in
  (* a legacy/foreign doc that PREDATES the validator — poked into the substrate before [attach]
     installs the $jsonSchema. (Once installed, the validator rejects such a write outright; the
     skip-policy is for docs that predate a tightened rule, exactly this.) *)
  let _ = Minimongo.insert backend (B.doc [ ("title", B.int 42) ]) in
  let h = T.attach task_def backend in
  let _ = T.insert h { id = ""; title = "Good one"; done_ = false; tags = [] } in
  List.length (T.find h ()) = 1
  && (let bad =
        List.filter_map (function Error es -> Some es | Ok _ -> None) (T.find_results h ())
      in
      match bad with [ es ] -> List.exists (fun e -> e.Sift.path = [ "title" ]) es | _ -> false)
  && T.count h () = 2 (* count is the substrate's truth — the skip is a READ policy, not a lie *)

let%test "typed: the model's $jsonSchema is INSTALLED at attach — bad writes are rejected (mongod parity)" =
  let h = T.attach task_def (Minimongo.create ()) in
  let _ = T.insert h { id = ""; title = "Valid one"; done_ = false; tags = [] } in
  (* a write that bypasses the codec (the escape hatch) but violates the SHAPE — title is an int — is
     rejected in-engine, exactly as mongod's installed $jsonSchema validator would reject it *)
  let wrong_type =
    match R.Collection.insert (T.collection h) (B.doc [ ("title", B.int 7); ("done", B.bool false) ]) with
    | exception Burrow_core.Refused.Refused (121, _) -> true
    | _ -> false
  in
  (* a refinement rode into the schema too: [min_len 3] became minLength, so "x" is rejected *)
  let too_short =
    match R.Collection.insert (T.collection h) (B.doc [ ("title", B.str "x"); ("done", B.bool false) ]) with
    | exception Burrow_core.Refused.Refused (121, _) -> true
    | _ -> false
  in
  wrong_type && too_short && T.count h () = 1 (* only the one valid insert landed *)

let%test "typed: validator is MODERATE — a doc that was already invalid stays updatable" =
  let backend = Minimongo.create () in
  let bad_id = Minimongo.insert backend (B.doc [ ("title", B.int 99) ]) in (* legacy garbage, pre-validator *)
  let h = T.attach task_def backend in
  (* moderate validationLevel: an update to a doc that did not satisfy the schema is NOT re-validated *)
  match T.update h ~where:Filter.[ eq f_id bad_id ] Update.(all [ set f_done true ]) with
  | n -> n = 1
  | exception Burrow_core.Refused.Refused (121, _) -> false

let%test "typed: cursor plugs into publish unchanged (the publication sees the typed window)" =
  let h = T.attach task_def (Minimongo.create ()) in
  let _ = T.insert h { id = ""; title = "Open A"; done_ = false; tags = [] } in
  let _ = T.insert h { id = ""; title = "Done B"; done_ = true; tags = [] } in
  R.publish "typed_open" (fun _ -> R.Cursor (T.cursor h ~where:Filter.[ eq f_done false ] ()));
  let seen = ref [] in
  let han = R.run_publication "typed_open" ~user_id:None ~params:[] ~on:(fun ev ->
      match ev with Reactive.Added { id; _ } -> seen := id :: !seen | _ -> ()) in
  han.Reactive.stop ();
  List.length !seen = 1

(* ── the extended typed Mongo surface: Filter (nin/regex/size/all), M (min/max/mul/pop/…), Sort, upsert ── *)
let%test "extended typed surface: Filter matchers, M modifiers, Sort, upsert, distinct all compile + run" =
  let h = T.attach task_def (Minimongo.create ()) in
  let _ = T.insert h { id = ""; title = "Apple"; done_ = false; tags = [ "fruit"; "red" ] } in
  let _ = T.insert h { id = ""; title = "Banana"; done_ = true; tags = [ "fruit" ] } in
  (* Filter: nin / regex / size / contains_all *)
  let q_nin = List.length (T.find h ~where:[ Filter.nin f_title [ "Apple" ] ] ()) = 1 in
  let q_re = match T.find h ~where:[ Filter.regex f_title "^App" ] () with [ t ] -> t.title = "Apple" | _ -> false in
  let q_all = List.length (T.find h ~where:[ Filter.contains_all f_tags [ "fruit"; "red" ] ] ()) = 1 in
  let q_size = List.length (T.find h ~where:[ Filter.size f_tags 1 ] ()) = 1 in
  (* Sort: typed keys *)
  let sorted = List.map (fun t -> t.title) (T.find h ~sort:Sort.(by [ asc f_title ]) ()) = [ "Apple"; "Banana" ] in
  (* M: pop / pull_all / set; typed selector *)
  let _ = T.update h ~where:[ Filter.eq f_title "Apple" ] Update.(all [ set f_done true; pop_last f_tags ]) in
  let popped = match T.find_one h ~where:[ Filter.eq f_title "Apple" ] () with Some t -> t.tags = [ "fruit" ] && t.done_ | None -> false in
  (* upsert: matched path updates; a fresh selector inserts *)
  let n1, ins1 = T.upsert h ~where:[ Filter.eq f_title "Cherry" ] Update.(all [ set f_done false; set_on_insert f_title "Cherry" ]) in
  let inserted = n1 = 1 && ins1 <> None && T.count h () = 3 in
  (* distinct: typed values of a field *)
  let titles = List.sort compare (T.distinct h f_title ()) in
  q_nin && q_re && q_all && q_size && sorted && popped && inserted && titles = [ "Apple"; "Banana"; "Cherry" ]

(* it would be taken for the whole new document otherwise, and what a form has not changed would be lost *)
let%test "a change with nothing in it leaves the documents as they are" =
  let h = T.attach task_def (Minimongo.create ()) in
  List.iter (fun title -> ignore (T.insert h { id = ""; title; done_ = false; tags = [ "fruit" ] })) [ "Apple"; "Banana" ];
  let before = T.find h () in
  T.update h ~where:[] (Update.all []) = 2
  && fst (T.upsert h ~where:[ Filter.eq f_title "Apple" ] (Update.all [])) = 1
  && T.find h () = before

(* a filter that is not understood would be every document, and a change the whole new one *)
let%test "raw hands down what it gets, and what is no filter, no order or no change is refused" =
  let is_refused raw b = match raw b with exception Invalid_argument _ -> true | _ -> false in
  let by_meaning = doc [ ("title", doc [ ("$meta", B.str "textScore") ]) ] in
  is_refused Filter.raw (B.str "Apple") && is_refused Sort.raw (B.str "title")
  && is_refused Update.raw (doc [ ("title", B.str "Cherry") ]) && is_refused Update.raw (B.Array [])
  && Sort.to_bson (Sort.raw by_meaning) = by_meaning
  && (let h = T.attach task_def (Minimongo.create ()) in
      ignore (T.insert h { id = ""; title = "Apple"; done_ = false; tags = [] });
      T.count h ~where:[ Filter.any [] ] () = 0 && T.count h ~where:[ Filter.any [ Filter.eq f_title "Apple" ] ] () = 1)

(* what a document has not is read as [None], as an empty list or as the default, and it is found by that *)
module Fox = struct
  type t = { id : string; city : string option; tags : string list; rank : int }

  let city = Sift.(opt "city" string) and tags = Sift.(opt_list "tags" string) and rank = Sift.(dft "rank" int 1)
  let codec =
    Sift.(seal (record (fun id city tags rank -> { id; city; tags; rank })
      |> field doc_id (fun f -> f.id) |> field city (fun f -> f.city) |> field tags (fun f -> f.tags) |> field rank (fun f -> f.rank)))
end

let foxes () =
  let h = T.attach (Def.v "foxes" Fox.codec) (Minimongo.create ()) in
  let raw id fields = ignore (R.Collection.insert (T.collection h) (doc (("_id", B.str id) :: fields))) in
  ignore (T.insert h { Fox.id = "ada"; city = Some "Oslo"; tags = [ "red"; "fast" ]; rank = 3 });
  ignore (T.insert h { Fox.id = "bob"; city = None; tags = []; rank = 1 });
  raw "old" []; raw "new" [ ("tags", B.array []); ("rank", i 2) ];
  h

let%test "a filter finds a document by what the model reads, also where the document has nothing" =
  let h = foxes () in
  let all = T.find h () in
  let holds filter meant = List.sort compare (T.find h ~where:[ filter ] ()) = List.sort compare (List.filter meant all) in
  List.for_all Fun.id
    Filter.[ holds (eq Fox.tags []) (fun f -> f.tags = []); holds (ne Fox.tags []) (fun f -> f.tags <> []);
             holds (size Fox.tags 0) (fun f -> f.tags = []); holds (size Fox.tags 2) (fun f -> List.length f.tags = 2);
             holds (in_ Fox.tags [ []; [ "blue" ] ]) (fun f -> f.tags = []); holds (nin Fox.tags [ [] ]) (fun f -> f.tags <> []);
             holds (contains_all Fox.tags []) (fun _ -> true); holds (contains_all Fox.tags [ "red" ]) (fun f -> List.mem "red" f.tags);
             holds (eq Fox.city None) (fun f -> f.city = None); holds (ne Fox.city None) (fun f -> f.city <> None);
             holds (in_ Fox.city [ None; Some "Bern" ]) (fun f -> f.city = None); holds (nin Fox.city [ None ]) (fun f -> f.city <> None);
             holds (ne Fox.city (Some "Oslo")) (fun f -> f.city <> Some "Oslo");
             holds (eq Fox.rank 1) (fun f -> f.rank = 1); holds (ne Fox.rank 1) (fun f -> f.rank <> 1); holds (eq Fox.rank 3) (fun f -> f.rank = 3);
             holds (lt Fox.rank 2) (fun f -> f.rank < 2); holds (lte Fox.rank 1) (fun f -> f.rank <= 1);
             holds (gt Fox.rank 1) (fun f -> f.rank > 1); holds (gte Fox.rank 1) (fun f -> f.rank >= 1); holds (gt Fox.rank 0) (fun f -> f.rank > 0) ]

let%test "a list of lists is empty when it has no list in it, and not when it has an empty one" =
  let cells = Sift.(opt_list "cells" (list int)) and marks = Sift.(opt_list "marks" (option string)) in
  let codec = Sift.(seal (record (fun id c m -> (id, c, m)) |> field doc_id (fun (id, _, _) -> id) |> field cells (fun (_, c, _) -> c) |> field marks (fun (_, _, m) -> m))) in
  let h = T.attach (Def.v "boards" codec) (Minimongo.create ()) in
  List.iter (fun board -> ignore (T.insert h board)) [ ("a", [], []); ("b", [ [] ], [ None ]); ("c", [ []; [ 1 ] ], [ Some "x"; None ]); ("d", [ [ 1 ] ], [ Some "x" ]) ];
  ignore (R.Collection.insert (T.collection h) (doc [ ("_id", B.str "e"); ("cells", B.array []); ("marks", B.array []) ]));
  let all = T.find h () in
  let holds filter meant = List.sort compare (T.find h ~where:[ filter ] ()) = List.sort compare (List.filter meant all) in
  List.length all = 5
  && List.for_all Fun.id
       Filter.[ holds (eq cells []) (fun (_, c, _) -> c = []); holds (ne cells []) (fun (_, c, _) -> c <> []); holds (size cells 0) (fun (_, c, _) -> c = []);
                holds (eq cells [ [] ]) (fun (_, c, _) -> c = [ [] ]); holds (in_ cells [ []; [ [] ] ]) (fun (_, c, _) -> c = [] || c = [ [] ]);
                holds (nin cells [ []; [ [] ] ]) (fun (_, c, _) -> not (c = [] || c = [ [] ]));
                holds (has cells []) (fun (_, c, _) -> List.mem [] c); holds (contains_all cells [ []; [ 1 ] ]) (fun (_, c, _) -> List.mem [] c && List.mem [ 1 ] c);
                holds (eq marks []) (fun (_, _, m) -> m = []); holds (ne marks []) (fun (_, _, m) -> m <> []); holds (has marks None) (fun (_, _, m) -> List.mem None m) ]

let%test "contains is a search for what somebody typed, and not a pattern" =
  let def = Def.v "books" Sift.(seal (record (fun id title -> (id, title)) |> field doc_id fst |> field (req "title" string) snd)) in
  let h = T.attach def (Minimongo.create ()) and title = Sift.(req "title" string) in
  let titles = [ "C++ (2nd ed.)"; "A c** story"; "[Draft] 50% \\ $5 ^ {a|b}?"; "the dunes" ] in
  List.iter (fun title -> ignore (T.insert h ("", title))) titles;
  let found typed = List.length (T.find h ~where:[ Filter.contains title typed ] ()) in
  List.for_all (fun title -> found title = 1 && found (String.uppercase_ascii title) = 1) titles
  && List.map found [ ""; "c++ ("; "c**"; "."; "DUNES"; "50% \\ $5 ^ {A|B}?"; "a\000"; "\xff" ] = [ 4; 1; 1; 1; 1; 1; 0; 0 ]

let%test "a change to None or to an empty list takes the field away, as a save does" =
  let h = foxes () in
  let ada change =
    ignore (T.update h ~where:[ Filter.eq Sift.doc_id "ada" ] change);
    match R.Collection.find_one (T.collection h) ~selector:(doc [ ("_id", B.str "ada") ]) () with Some d -> List.map fst (B.fields d) | None -> []
  in
  ada (Update.set Fox.city None) = [ "_id"; "tags"; "rank" ]
  && ada Update.(all [ set Fox.tags []; set_on_insert Fox.city None; max Fox.city None ]) = [ "_id"; "rank" ]
  && ada (Update.set Fox.city (Some "Bern")) = [ "_id"; "rank"; "city" ]
  && ada (Update.min Fox.city None) = [ "_id"; "rank" ]

let%test "a change is checked as a save is: all that is wrong is told, and nothing is written" =
  let h = T.attach task_def (Minimongo.create ()) in
  let id = T.insert h { id = ""; title = "Apple"; done_ = false; tags = [ "fruit" ] } in
  let wrong change = match T.update h ~where:[] change with exception T.Invalid es -> List.map (fun (e : Sift.error) -> String.concat "." e.path) es | _ -> [] in
  wrong Update.(all [ set f_title " a "; set f_done true; push f_tags "RED" ]) = [ "title"; "tags.0" ]
  && wrong (Update.add_to_set f_tags "") = [ "tags.0" ]
  && T.find h () = [ { id; title = "Apple"; done_ = false; tags = [ "fruit" ] } ]
  && T.update h ~where:[] Update.(all [ set f_title " Pear "; push f_tags "red" ]) = 1
  && T.find h () = [ { id; title = "Pear"; done_ = false; tags = [ "fruit"; "red" ] } ]

(* ── indexes: declarative, reconciled at attach, unique enforced in-memory (Meteor-beating) ── *)
type usr = { id : string; email : string; team : string }
let uf_id = Sift.doc_id
let uf_email = Sift.(req "email" string)
let uf_team = Sift.(req "team" string)
let usr_codec =
  Sift.(seal (record (fun id email team -> { id; email; team })
    |> field uf_id (fun u -> u.id) |> field uf_email (fun u -> u.email) |> field uf_team (fun u -> u.team)))

let%test "index reconcile: declared indexes are created at attach; unique is enforced in-memory" =
  let def = Def.v "usrs1" usr_codec ~indexes:Index.[ unique (asc uf_email); asc uf_team ] in
  let h = T.attach def (Minimongo.create ()) in
  let names = List.sort compare (R.Collection.index_names (T.collection h)) in
  let created = names = List.sort compare [ Index.name Index.(unique (asc uf_email)); Index.name Index.(asc uf_team) ] in
  let _ = T.insert h { id = ""; email = "a@x.io"; team = "red" } in
  (* a second insert with the SAME email violates the unique index — enforced in-memory (parity) *)
  let dup_rejected = match T.insert h { id = ""; email = "a@x.io"; team = "blue" } with
    | exception T.Invalid [ { path = [ "email" ]; code = "taken"; _ } ] -> true
    | _ -> false in
  let other_ok = (try ignore (T.insert h { id = ""; email = "b@x.io"; team = "red" }); true with _ -> false) in
  created && dup_rejected && other_ok

let%test "index reconcile: re-attach is idempotent; a removed declaration DROPS the fennec orphan" =
  let backend = Minimongo.create () in
  let d1 = Def.v "usrs2" usr_codec ~indexes:Index.[ unique (asc uf_email); asc uf_team ] in
  let _ = T.attach d1 backend in
  let n1 = List.length (Minimongo.index_names backend) in
  (* re-attach the SAME declaration → idempotent (no new indexes) *)
  let _ = T.attach d1 backend in
  let n2 = List.length (Minimongo.index_names backend) in
  (* a NARROWER declaration (team dropped) → the team index is a fennec orphan, auto-dropped *)
  let d2 = Def.v "usrs2" usr_codec ~indexes:Index.[ unique (asc uf_email) ] in
  let _ = T.attach d2 backend in
  let after = Minimongo.index_names backend in
  n1 = 2 && n2 = 2 && after = [ Index.name Index.(unique (asc uf_email)) ]

let%test "index declarations of one collection add up, and the same one again counts once" =
  let def = Def.v "usrs3" usr_codec in
  Def.index def Index.[ unique (asc uf_email) ];
  Def.index def Index.[ asc uf_team ];
  Def.index def Index.[ asc uf_team ];
  let h = T.attach def (Minimongo.create ()) in
  List.sort compare (R.Collection.index_names (T.collection h)) = [ "fx_m_team_1"; "fx_u_email_1" ]

let%test "an index of columns is declared like the others, whether the database has such or not" =
  let h = T.attach (Def.v "usrs5" usr_codec ~indexes:Index.[ columns [ asc uf_team; asc uf_email ]; asc uf_team ]) ~strict:true (Minimongo.create ()) in
  let teams () = List.length (T.find h ~where:[ Filter.eq uf_team "red" ] ()) in
  ignore (T.insert h { id = ""; email = "a@x.io"; team = "red" });
  teams () = 1 && List.mem "fx_m_team_1" (R.Collection.index_names (T.collection h))
  && (match T.attach (Def.v "usrs6" usr_codec ~indexes:Index.[ unique (columns [ asc uf_team ]) ]) (Minimongo.create ()) with
      | exception Invalid_argument why -> Hunt_unit.contains why "neither unique"
      | _ -> false)

let%test "a unique index is for those that have a value: any number may be without one" =
  let nick = Sift.(opt "nick" string) and mails = Sift.(opt_list "mails" string) and badge = Sift.(opt "badge" int) in
  let codec =
    Sift.(seal (record (fun id nick mails badge -> (id, nick, mails, badge)) |> field uf_id (fun (id, _, _, _) -> id) |> field nick (fun (_, n, _, _) -> n)
      |> field mails (fun (_, _, m, _) -> m) |> field badge (fun (_, _, _, b) -> b)))
  in
  let h = T.attach (Def.v "usrs4" codec ~indexes:Index.[ unique (asc nick); unique (asc mails); unique (compound [ asc uf_id; desc badge ]) ]) (Minimongo.create ()) in
  let taken row = match T.insert h row with exception T.Invalid [ { code = "taken"; _ } ] -> false | _ -> true in
  taken ("a", None, [], None) && taken ("b", None, [], None) && taken ("c", Some "rusty", [ "c@x.io"; "r@x.io" ], Some 1)
  && (not (taken ("d", Some "rusty", [], None))) && (not (taken ("d", None, [ "r@x.io" ], None)))
  && (* whoever gives their last address back has an empty list in the database, and none *)
  List.for_all (fun (id, mail) -> T.update h ~where:[ Filter.eq uf_id id ] (Update.push mails mail) = 1 && T.update h ~where:[ Filter.eq uf_id id ] (Update.pull mails mail) = 1)
    [ ("a", "a@x.io"); ("b", "b@x.io") ]
  && List.sort compare (R.Collection.index_names (T.collection h)) = [ "fx_up__id_1__badge_-1"; "fx_up_mails_1"; "fx_up_nick_1" ]

let%test "index names: deterministic, spec-encoding, fennec-prefixed (reconcile matches by name)" =
  Index.name Index.(unique (asc uf_email)) = "fx_u_email_1"
  && Index.name Index.(asc uf_team) = "fx_m_team_1"
  && Index.is_fennec_name "fx_m_team_1"
  && not (Index.is_fennec_name "_id_")

let () = exit (Hunt_unit.run ())
