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

let%test "a list of arguments has as many as are taken, and each is what its codec says" =
  let open Sift in
  encode_args (a3 int string bool) (1, "b", true) = [ i 1; B.str "b"; Bson.Bool true ]
  && encode_args a0 () = []
  && decode_args (a3 int string bool) [ i 1; B.str "b"; Bson.Bool true ] = Ok (1, "b", true)
  && decode_args (a2 int bool) [ i 1 ] = Error "expected 2 arguments, got 1"
  && decode_args (a1 int) [] = Error "expected 1 argument, got 0"
  && decode_args a0 [ i 1 ] = Error "expected no arguments, got 1"
  && decode_args (a2 int string) [ i 1; i 2 ] = Error "expected string, got int"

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

(* ── typed documents over the reactive engine. What a type says of a document is tested in burrow; here is what stands between ── *)
module T = Fennec_pulse.Typed.Make (R)

type task = { id : string; title : string; done_ : bool; tags : string list }

let f_title = Sift.(req "title" (min_len 3 (trim string)))
let f_done = Sift.(req "done" bool)
let f_tags = Sift.(opt_list "tags" (slug string))

let task_codec =
  Sift.(
    seal
      (record (fun id title done_ tags -> { id; title; done_; tags })
      |> field doc_id (fun t -> t.id)
      |> field f_title (fun t -> t.title)
      |> field f_done (fun t -> t.done_)
      |> field f_tags (fun t -> t.tags)))

let task_def = Def.v "ttasks" task_codec ~indexes:Index.[ asc f_done; unique (asc f_title) ]
let task ?(done_ = false) ?(tags = []) title = { id = ""; title; done_; tags }

let with_tasks titles =
  let h = T.attach task_def (Minimongo.create ()) in
  ignore (T.insert_many h (List.map task titles)); h

let titles = List.map (fun t -> t.title)

let%test "typed: what is written is checked, and read as it was written" =
  let h = with_tasks [ "  Buy milk " ] in
  let wrong = match T.insert h (task "x" ~tags:[ "Bad Tag" ]) with exception Sift.Invalid es -> List.length es | _ -> 0 in
  let milk = Option.get (T.find_one h ~where:[ Filter.eq f_title "Buy milk" ] ()) in
  wrong = 2 && T.save h { milk with done_ = true } = { milk with done_ = true }
  && T.find h ~where:[ Filter.eq f_done true ] () = [ { milk with done_ = true } ]
  && T.count h () = 1 && T.distinct h f_title () = [ "Buy milk" ]
  && T.remove h ~where:[ Filter.eq Sift.doc_id milk.id ] = 1

let%test "typed: the indexes and the validator are there, also for what is written beside" =
  let h = with_tasks [ "Buy milk" ] in
  List.sort compare (R.Collection.index_names (T.collection h)) = [ "fx_m_done_1"; "fx_u_title_1" ]
  && (match R.Collection.insert (T.collection h) (B.doc [ ("title", B.int 7); ("done", B.bool false) ]) with
      | exception Burrow_core.Refused.Refused (121, _) -> true
      | _ -> false)

let%test "typed: of a limit of zero there are no documents, and less than none are not skipped" =
  let h = with_tasks [ "Apple"; "Banana"; "Cherry" ] in
  let sort = Sort.(by [ asc f_title ]) and names = Projection.v ~fields:[ ("title", i 1); ("_id", i 0) ] ~decode:(Sift.field_get f_title) in
  let seen ?skip ?limit () = titles (T.find h ~sort ?skip ?limit ()) in
  let agree ?skip ?limit () =
    seen ?skip ?limit () = T.project h names ~sort ?skip ?limit ()
    && List.length (seen ?skip ?limit ()) = List.length (R.Collection.fetch (T.cursor h ~sort ?skip ?limit ()))
  in
  seen ~limit:0 () = [] && seen ~limit:(-1) () = [] && seen ~skip:(-1) ~limit:2 () = [ "Apple"; "Banana" ] && seen ~skip:2 () = [ "Cherry" ]
  && agree () && agree ~limit:0 () && agree ~limit:(-1) () && agree ~skip:(-1) () && agree ~skip:1 ~limit:1 ()

let%test "typed: an upsert says how many it changed or which one it made, and what is taken is said at its field" =
  let h = with_tasks [ "Apple"; "Banana" ] in
  let upsert title change = T.upsert h ~where:[ Filter.eq f_title title ] change in
  upsert "Apple" (Update.set f_done true) = (1, None)
  && upsert "Apple" (Update.all []) = (1, None)
  && (match upsert "Cherry" (Update.set f_done false) with 1, Some id -> T.count h ~where:[ Filter.eq Sift.doc_id id ] () = 1 | _ -> false)
  && (match upsert "Apple" (Update.set f_title "Banana") with
      | exception Sift.Invalid [ { path = [ "title" ]; code = "taken"; _ } ] -> true
      | _ -> false)

let%test "typed: a cursor is what a publication sends, and of a projection only its fields" =
  let h = with_tasks [ "Open A"; "Done B" ] in
  ignore (T.update h ~where:[ Filter.eq f_title "Done B" ] (Update.set f_done true));
  let names = Projection.v ~fields:[ ("title", i 1) ] ~decode:(Sift.field_get f_title) in
  R.publish "typed_open" (fun _ -> R.Cursor (T.cursor h ~where:[ Filter.eq f_done false ] ~project:names ()));
  let seen = ref [] in
  let sub = R.run_publication "typed_open" ~user_id:None ~params:[] ~on:(function Reactive.Added { fields; _ } -> seen := fields :: !seen | _ -> ()) in
  sub.Reactive.stop ();
  !seen = [ [ ("title", B.str "Open A") ] ]

let () = exit (Hunt_unit.run ())
