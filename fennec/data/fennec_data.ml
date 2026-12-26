module Url = Burrow_core.Url
module Backend = Burrow_core.Backend
module Reads = Reads

type database = Open of Burrow_db.t | Missing of string
type collection = Of of { it : Burrow_db.collection; name : string } | Nowhere of string

let database = ref (Missing "the data layer is not booted; Fennec.serve does that when the server starts")

(* in memory it is the same one however often it is opened, as on a disk *)
let memory = lazy (Burrow_db.in_memory ())

let connect ~sw ?net (url : Url.t) =
  match (url, net) with
  | Memory, _ -> Lazy.force memory
  | Burrow ({ endpoint = Some e; _ } as b), Some net -> (
    try Burrow_db.connect_to ~sw ~net url
    with (Unix.Unix_error _ | Eio.Io _) as why ->
      let why =
        match why with
        | Unix.Unix_error (EADDRINUSE, _, _) -> "another program has it"
        | Unix.Unix_error (code, _, _) -> Unix.error_message code
        | why -> Printexc.to_string why
      in
      Printf.eprintf "[fennec] no port for mongosh at %s:%d: %s\n%!" e.host e.port why;
      Burrow_db.connect_to ~sw (Burrow { b with endpoint = None }))
  | Burrow b, None -> Burrow_db.connect_to ~sw (Burrow { b with endpoint = None })
  | (Burrow _ | Mongo _), _ -> Burrow_db.connect_to ~sw url

exception Unusable of { why : string; files : string option }

let () = Printexc.register_printer (function Unusable { why; _ } -> Some ("Fennec: " ^ why) | _ -> None)

let try_connect ~sw ?net url =
  let files = match (url : Url.t) with Burrow { dir; db; _ } -> Some (Filename.concat dir db) | Memory | Mongo _ -> None in
  try connect ~sw ?net url
  with Burrow_core.Query.Refused.Refused (_, why) | Invalid_argument why | Failure why -> raise (Unusable { why; files })

(* without an address an app may well run, and only what asks for data says that there is none *)
let open_ ~sw ?net () =
  Option.iter (fun why -> raise (Unusable { why; files = None })) (Fennec_address.mistake ());
  database := match Fennec_address.current () with Missing why -> Missing why | At url -> Open (try_connect ~sw ?net url)

let open_on sw = open_ ~sw ()
let steps = ref []
let on_boot f = steps := f :: !steps

let boot ~sw ~net () =
  open_ ~sw ~net ();
  List.iter (fun f -> f ()) (List.rev !steps)

let is_there () = match !database with Open _ -> true | Missing _ -> false
let collection_names () = match !database with Open db -> Burrow_db.collection_names db | Missing _ -> []
let collection ~name () = match !database with Open db -> Of { it = Burrow_db.collection db name; name } | Missing why -> Nowhere why
let others = Atomic.make 0
let in_memory () = Of { it = Burrow_db.collection (Burrow_db.in_memory ()) "c"; name = Printf.sprintf "\000%d" (Atomic.fetch_and_add others 1) }
let it = function Of c -> c.it | Nowhere why -> failwith ("Fennec: " ^ why)

(* ── each operation there ── *)

let insert c = Burrow_db.insert (it c)
let insert_many c = Burrow_db.insert_many (it c)
let update c = Burrow_db.update (it c)
let remove ?collation c = Burrow_db.remove ?collation (it c)
let write ?ordered ?collation c = Burrow_db.write ?ordered ?collation (it c)

let find_and_update ?sort ?fields ?filters ?upsert ?after ?collation c =
  Burrow_db.find_and_update ?sort ?fields ?filters ?upsert ?after ?collation (it c)

let find_and_remove ?sort ?fields ?collation c = Burrow_db.find_and_remove ?sort ?fields ?collation (it c)
let observe_changes c = Burrow_db.observe_changes (it c)
let observe c = Burrow_db.observe (it c)
let observe_count ?collation c = Burrow_db.observe_count ?collation (it c)
let watch c = Burrow_db.watch (it c)

(* ── what is read is noticed, for whoever wants to know what an answer rests on ── *)

let name = function Of c -> c.name | Nowhere _ -> ""

(* any change of the collection; what was found there is not compared, so whoever listens is told at once *)
let all c =
  let begin_ ~changed = let { Backend.stop } = watch c (fun _ -> changed ()) in changed (); stop in
  { Reads.key = All (name c); begin_ }

(* What the query found is compared with what whoever listens finds first: something may have been written in between. *)
let query ?found c (q : Backend.query) =
  let begin_ ~changed =
    let first = Hashtbl.create 8 and is_first = Atomic.make true in
    let added id fields = if Atomic.get is_first then Hashtbl.replace first id fields else changed () in
    let { Backend.stop } = observe_changes c q ~added ~changed:(fun _ _ _ -> changed ()) ~removed:(fun _ -> changed ()) in
    Atomic.set is_first false;
    let is_there doc = Option.fold ~none:false ~some:(Bson.same (Query.Diff.fields_without_id doc)) (Hashtbl.find_opt first (Query.Diff.doc_id doc)) in
    (match found with Some docs when List.compare_length_with docs (Hashtbl.length first) = 0 && List.for_all is_there docs -> () | _ -> changed ());
    stop
  in
  (* some queries can only be asked and not observed *)
  let begin_ ~changed = try begin_ ~changed with Query.Refused.Refused _ -> (all c).begin_ ~changed in
  { Reads.key = Query (name c, q); begin_ }

let number ?collation c selector found =
  let begin_ ~changed = let { Backend.stop } = observe_count ?collation c selector (fun n -> if n <> found then changed ()) in stop in
  { Reads.key = Number (name c, selector, collation); begin_ }

let noting read found = Reads.note (fun () -> read found); found
let find c q = noting (fun found -> query c q ~found) (Burrow_db.find (it c) q)
let find_one c q = noting (fun found -> query c { q with limit = 1 } ~found:(Option.to_list found)) (Burrow_db.find_one (it c) q)
let iter ?size c q tell = noting (fun () -> query c q) (Burrow_db.iter ?size (it c) q tell)
let count ?collation c selector = noting (number ?collation c selector) (Burrow_db.count ?collation (it c) selector)
let estimated_count c = noting (fun _ -> all c) (Burrow_db.estimated_count (it c))

let distinct ?collation c key selector =
  noting (fun _ -> query c (Backend.query ~selector ~fields:(Bson.doc [ (key, Bson.int 1) ]) ?collation ())) (Burrow_db.distinct ?collation (it c) key selector)

(* the other collections that a pipeline reads *)
let rec lookups : Bson.t -> string list = function
  | Document fields ->
    List.concat_map (function ("from" | "coll" | "$unionWith"), Bson.String name -> [ name ] | _, value -> lookups value) fields
  | Array values -> List.concat_map lookups values
  | _ -> []

let note_pipeline c stages =
  Reads.note (fun () -> all c);
  List.iter (fun name -> Reads.note (fun () -> all (collection ~name ()))) (List.concat_map lookups stages)

let aggregate ?collation c stages = let found = Burrow_db.aggregate ?collation (it c) stages in note_pipeline c stages; found
let iter_aggregate ?size ?collation c stages tell = Burrow_db.iter_aggregate ?size ?collation (it c) stages tell; note_pipeline c stages

let fence c = Burrow_db.fence (it c)
let ensure_index ?partial ?expire_after ?options ?collation ?name ?unique ?sparse c =
  Burrow_db.ensure_index ?partial ?expire_after ?options ?collation ?name ?unique ?sparse (it c)
let drop_index c = Burrow_db.drop_index (it c)
let index_names c = Burrow_db.index_names (it c)
let ensure_collation c = Burrow_db.ensure_collation (it c)
let ensure_validator c = Burrow_db.ensure_validator (it c)

let%fixture pack fields = Bson.doc fields
let%fixture by_id id = Backend.query ~selector:(pack [ ("_id", Bson.str id) ]) ()

let%test_unit "an answer hears of what it has read, however that was read, and of nothing else" =
  Eio_main.run @@ fun _ ->
  let c = in_memory () in
  let set id n = ignore (update c ~upsert:true (pack [ ("_id", Bson.str id) ]) (pack [ ("$set", pack [ ("n", Bson.int n) ]) ])) in
  set "ada" 1; set "ben" 1;
  let ways =
    [ ("find", fun () -> ignore (find c (by_id "ada"))); ("find_one", fun () -> ignore (find_one c (by_id "ada")));
      ("count", fun () -> ignore (count c (pack [ ("n", pack [ ("$gt", Bson.int 1) ]) ])));
      ("distinct", fun () -> ignore (distinct c "n" (pack [ ("_id", Bson.str "ada") ])));
      ("iter", fun () -> iter c (by_id "ada") ignore) ]
  in
  let hears (what, read) =
    set "ada" 1;
    let (), reads = Reads.ask (fun () -> read (); read ()) in
    let told = ref 0 in
    let ground = Reads.stand_on reads ~answer:() read ~changed:(fun () -> incr told) in
    ignore (Reads.still ground);
    told := 0;
    set "ben" 1; ignore (insert c (pack [ ("n", Bson.int 0) ]));
    Hunt_unit.check_eq ~show:string_of_int (what ^ ": others are nothing to it") ~expected:0 ~got:!told;
    set "ada" 2;
    Hunt_unit.check_eq ~show:string_of_int (what ^ ": its own is") ~expected:1 ~got:!told;
    Reads.leave ground;
    set "ada" 3;
    Hunt_unit.check_eq ~show:string_of_int (what ^ ": and nothing once it has left") ~expected:1 ~got:!told
  in
  List.iter hears ways;
  Hunt_unit.check "what reads nothing rests on nothing" (Reads.none (snd (Reads.ask ignore)))

let%test_unit "what was written between the reading and the listening is not missed, and an answer that reads something else follows that" =
  Eio_main.run @@ fun _ ->
  let c = in_memory () in
  let set id to_ = ignore (update c ~upsert:true (pack [ ("_id", Bson.str id) ]) (pack [ ("$set", pack [ ("to", Bson.str to_) ]) ])) in
  let to_ id = Option.bind (find_one c (by_id id)) (fun doc -> Bson.get_string doc "to") in
  (* ada says whose word counts, and that one says yes or no *)
  let answer () = Option.bind (to_ "ada") to_ in
  set "ada" "ben"; set "ben" "yes"; set "eve" "yes";
  let told = ref 0 in
  let first, reads = Reads.ask answer in
  set "ben" "no";
  let ground = Reads.stand_on reads ~answer:first answer ~changed:(fun () -> incr told) in
  Hunt_unit.check "told at once" (!told = 1 && not (Reads.still ground));
  set "ada" "eve";
  Hunt_unit.check "the same answer by another way" (Reads.still ground);
  told := 0;
  set "ben" "yes";
  Hunt_unit.check "ben has no say any more" (!told = 0);
  set "eve" "no";
  Hunt_unit.check "but eve has" (!told = 1 && not (Reads.still ground));
  Reads.leave ground

let%test "the other collections of a pipeline are read, too" =
  lookups
    (Bson.array
       [ pack [ ("$lookup", pack [ ("from", Bson.str "dens"); ("as", Bson.str "d"); ("pipeline", Bson.array [ pack [ ("$unionWith", Bson.str "packs") ] ]) ]) ];
         pack [ ("$unionWith", pack [ ("coll", Bson.str "foxes") ]) ] ])
  = [ "dens"; "packs"; "foxes" ]
