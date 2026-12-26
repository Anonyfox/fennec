module D = Fennec_data
module B = Bson
module Backend = Burrow_core.Backend

type change = Change of (string * B.t) | Delete

let set fields = Change ("$set", B.doc fields)
let unset names = Change ("$unset", B.doc (List.map (fun name -> (name, B.str "")) names))
let delete = Delete

type how = At_start | In_the_background | By_hand
type t = { name : string; date : string; written : string; how : how; compatible : bool; body : unit -> unit }

exception Stop of string

let () = Printexc.register_printer (function Stop why -> Some why | _ -> None)

let known : t list ref = ref []
let ensured : (string * (unit -> unit)) list ref = ref []

let id one = one.date ^ " " ^ one.name
let in_order several = List.sort (fun a b -> compare (id a) (id b)) several

let register ~date ~file ~written ~how ~compatible body =
  known := in_order ({ name = Filename.remove_extension (Filename.basename file); date; written; how; compatible; body } :: !known)

let ensure ~file what body = ensured := !ensured @ [ (Printf.sprintf "%s (%s)" what file, body) ]
let that_run how = List.filter (fun one -> one.how = how) !known
let names how = List.map (fun one -> one.name) (that_run how)
let tell fmt = Printf.ksprintf (Printf.eprintf "fennec: %s\n%!") fmt

(* ── what each database has seen ── *)

let notes () = D.collection ~name:"_fennec_migrations" ()
let of_ one = B.doc [ ("_id", B.str (id one)) ]
let note one = D.find_one (notes ()) (Backend.query ~selector:(of_ one) ())
let is_done note = B.get_bool note "done" = Some true
let has_run one = Option.fold ~none:false ~some:is_done (note one)
let note_that one fields = ignore (D.update (notes ()) ~upsert:true (of_ one) (B.doc [ ("$set", B.doc fields) ]))

let note_done one ~took =
  note_that one
    [ ("done", B.bool true); ("at", B.time (Unix.gettimeofday ())); ("took", B.float took); ("written", B.str one.written);
      ("by_hand", B.bool (one.how = By_hand)); ("compatible", B.bool one.compatible) ]

(* ── the rows ── *)

(* What the migration that runs here has counted. [portions] are written on their own, with how far it is. *)
type run = { one : t; portions : bool; between : float -> unit; mutable calls : int; mutable changed : (string * int) list }

let running : run Eio.Fiber.key = Eio.Fiber.create_key ()

let count_changed run coll n =
  run.changed <- (match List.assoc_opt coll run.changed with Some m -> (coll, m + n) :: List.remove_assoc coll run.changed | None -> (coll, n) :: run.changed)

(* A condition on an [_id] is one on its type, too, so they are gone through one type after the other. *)
let kinds = [ "minKey"; "null"; "number"; "string"; "object"; "binData"; "objectId"; "bool"; "date"; "timestamp"; "maxKey" ]
let at_once = 200

let after (kind, last) where =
  let there = B.doc [ ("_id", B.doc (("$type", B.str kind) :: Option.fold ~none:[] ~some:(fun last -> [ ("$gt", last) ]) last)) ] in
  Backend.query ~selector:(match where with None -> there | Some where -> B.doc [ ("$and", B.array [ there; where ]) ]) ~sort:(B.doc [ ("_id", B.int 1) ]) ~limit:at_once ()

let brief id = B.brief (match id with B.Object_id hex -> B.str hex | id -> id)

let stop_at name row why = raise (Stop (Printf.sprintf "%s %s: %s" name (brief (Option.value (B.get row "_id") ~default:B.Null)) why))
let why = function Stop why | Failure why | Burrow_core.Refused.Refused (_, why) -> why | e -> Printexc.to_string e

let write_of name change row =
  let selector = B.doc [ ("_id", Option.value (B.get row "_id") ~default:B.Null) ] in
  match change row with
  | changes when List.mem Delete changes -> Some (Backend.Remove { selector; multi = false })
  | changes -> (
    (* [$set] is there once *)
    let fields operator = List.concat_map (function Change (o, fields) when o = operator -> B.fields fields | _ -> []) changes in
    match List.filter_map (fun o -> match fields o with [] -> None | fields -> Some (o, B.doc fields)) [ "$set"; "$unset" ] with
    | [] -> None
    | change -> Some (Backend.Update { selector; change = B.doc change; multi = false; upsert = false; filters = [] }))
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> stop_at name row (why e)

(* how many of these rows are not as they were *)
let change_rows coll name change rows =
  match List.filter_map (fun row -> Option.map (fun write -> (row, write)) (write_of name change row)) rows with
  | [] -> 0
  | writes ->
    let written = D.write ~ordered:false coll (List.map snd writes) in
    List.iter (fun (nth, refused) -> stop_at name (fst (List.nth writes nth)) (why refused)) written.refused;
    written.modified + written.removed

let each name ?where change =
  let run = match Eio.Fiber.get running with Some run -> run | None -> failwith "Fennec.Migration.each: only a migration does this" in
  let nth = Printf.sprintf "each%d" run.calls and coll = D.collection ~name () in
  run.calls <- run.calls + 1;
  let place = if run.portions then Option.bind (note run.one) (fun note -> B.get note nth) else None in
  let seen = Option.value (Option.bind place (fun place -> B.get_int place "seen")) ~default:0 in
  let start = match place with None -> (List.hd kinds, None) | Some place -> (Option.value (B.get_string place "kind") ~default:"maxKey", B.get place "last") in
  let of_all = lazy (match where with None -> D.estimated_count coll | Some where -> seen + D.count coll where) in
  let told = ref (Unix.gettimeofday ()) in
  let rec from ((kind, _) as place) ~seen =
    let began = Unix.gettimeofday () in
    let portion () =
      let rows = D.find coll (after place where) in
      let changed = change_rows coll name change rows in
      let last = List.fold_left (fun _ row -> B.get row "_id") None rows in
      let seen = seen + List.length rows in
      if run.portions && rows <> [] then
        note_that run.one [ (nth, B.doc (("kind", B.str kind) :: ("seen", B.int seen) :: Option.fold ~none:[] ~some:(fun last -> [ ("last", last) ]) last)) ];
      (last, List.length rows, changed, seen)
    in
    let last, found, changed, seen = if run.portions then Burrow_db.transaction portion else portion () in
    count_changed run name changed;
    let now = Unix.gettimeofday () in
    if now -. !told > 10. then begin
      told := now;
      tell "the migration %s has seen %d of %d in %s" run.one.name seen (max seen (Lazy.force of_all)) name
    end;
    run.between (now -. began);
    if found = at_once then from (kind, last) ~seen
    else
      match List.drop_while (( <> ) kind) kinds with
      | _ :: next :: _ -> from (next, None) ~seen
      | _ -> ()
  in
  from start ~seen

let run_it one ~portions ~between =
  let run = { one; portions; between; calls = 0; changed = [] } in
  Eio.Fiber.with_binding running run one.body;
  List.rev run.changed

(* [each] has counted; what a migration writes by itself, nobody has *)
let in_words = function
  | [] -> "ran"
  | [ (_, 0) ] -> "changed nothing"
  | changed -> "changed " ^ String.concat ", " (List.map (fun (coll, n) -> Printf.sprintf "%d in %s" n coll) changed)

(* ── at the start ── *)

(* What a newer program has done here. What this one does not know and is older was deleted, years after it had run. If there is one of the same date
   that has not run, it is that one, under another name, and would run twice. *)
let of_a_newer_one () =
  let by_themselves = List.filter (fun one -> one.how <> By_hand) !known in
  let newest = List.fold_left (fun newest one -> max newest (id one)) "" by_themselves in
  let is_that_one name one = String.starts_with ~prefix:(one.date ^ " ") name && not (has_run one) in
  List.filter_map
    (fun note ->
      let says what = B.get_bool note what = Some true in
      match B.get_string note "_id" with
      | Some name when not (says "compatible" || says "by_hand" || List.exists (fun one -> id one = name) !known) ->
        if name > newest || List.exists (is_that_one name) by_themselves then Some name else None
      | _ -> None)
    (D.find (notes ()) (Backend.query ()))

let heed_newer ~accept_newer =
  match of_a_newer_one () with
  | [] -> ()
  | several ->
    let several = String.concat ", " (List.map (Printf.sprintf "%S") several) in
    let what = Printf.sprintf "this database has seen a migration that is not in this program: %s. The program is older than its data, or the file has another name now" several in
    if accept_newer then tell "%s. It starts all the same, as --accept-newer says." what
    else if Paw.Setting.is_dev () then tell "%s. In development it starts all the same; `fennec clean --db` begins with a new database." what
    else raise (Stop (what ^ ". Start the newer one, or this one with --accept-newer if its writes can do no harm"))

let tell_of_edited () =
  if Paw.Setting.is_dev () then
    List.iter
      (fun one ->
        match note one with
        | Some note when is_done note && B.get_string note "written" <> Some one.written ->
          tell "migrations/%s.ml has been changed since it ran in this database, and does not run again. `fennec clean --db` begins with a new one." one.name;
          note_that one [ ("written", B.str one.written) ]
        | _ -> ())
      !known

let pending how = List.filter (fun one -> not (has_run one)) (that_run how)
let is_pending () = D.is_there () && (pending At_start <> [] || pending In_the_background <> [])

let once_before_the_start one =
  let began = Unix.gettimeofday () in
  match
    Burrow_db.transaction (fun () ->
        let changed = run_it one ~portions:false ~between:ignore in
        note_done one ~took:(Unix.gettimeofday () -. began);
        changed)
  with
  | changed ->
    let took = Unix.gettimeofday () -. began in
    tell "the migration %s %s in %.1f s" one.name (in_words changed) took;
    if took > 10. then tell "Nobody was answered meanwhile. let%%migration[@background] %S would have run beside the server." one.date
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> raise (Stop (Printf.sprintf "the migration %s failed, and nothing of it was kept. %s" one.name (why e)))

let see_to_it (what, body) =
  try Burrow_db.transaction body with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> raise (Stop (Printf.sprintf "%s could not be made sure of: %s" what (why e)))

let at_start ~clock ~accept_newer =
  if D.is_there () then begin
  heed_newer ~accept_newer;
  tell_of_edited ();
  if pending At_start <> [] || !ensured <> [] then
    Lease.hold ~clock "the start" ~waiting:(fun () -> if pending At_start <> [] then tell "another server runs the migrations: this one waits") @@ fun still ->
    List.iter (fun one -> still (); if not (has_run one) then once_before_the_start one) (that_run At_start);
    still ();
    List.iter see_to_it !ensured
  end

(* ── beside the server ── *)

let in_the_background ~clock =
  if D.is_there () && pending In_the_background <> [] then
    Lease.hold ~clock "the background" @@ fun still ->
    (* half of the time is for the visitors *)
    let between took = still (); Eio.Time.sleep clock took in
    let rec all = function
      | [] -> ()
      | one :: rest -> (
        let began = Unix.gettimeofday () in
        match
          let changed = run_it one ~portions:true ~between in
          note_done one ~took:(Unix.gettimeofday () -. began);
          changed
        with
        | changed -> tell "the migration %s has been seen through: it %s" one.name (in_words changed); all rest
        | exception ((Eio.Cancel.Cancelled _ | Lease.Lost) as e) -> raise e
        | exception e -> tell "the migration %s stopped, and goes on from there with the next start. %s" one.name (why e))
    in
    all (pending In_the_background)

exception Only_tried

let by_hand ~clock ~dry name =
  match List.find_opt (fun one -> one.name = name) !known with
  | None ->
    Error
      (match names By_hand with
      | [] -> Printf.sprintf "there is no migration %s, and none that runs by hand" name
      | several -> Printf.sprintf "there is no migration %s. By hand run: %s" name (String.concat ", " several))
  | Some one -> (
    let changed = ref [] and began = Unix.gettimeofday () in
    let run () = changed := run_it one ~portions:false ~between:ignore in
    match
      if dry then try Burrow_db.transaction (fun () -> run (); raise Only_tried) with Only_tried -> ()
      else
        Lease.hold ~clock "the start" @@ fun _still ->
        Burrow_db.transaction (fun () -> run (); note_done one ~took:(Unix.gettimeofday () -. began))
    with
    | () -> Ok (Printf.sprintf "%s: %s%s" name (in_words !changed) (if dry then ", but only to try it: all is as before" else ""))
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> Error (Printf.sprintf "%s failed, and nothing of it was kept. %s" name (why e)))

let%fixture forget () = known := []; ensured := []
let%fixture is what (n : int) = B.doc [ ("_id", B.str (Printf.sprintf "%04d" n)); what ]
let%fixture shelf rows = let coll = D.collection ~name:"shelf" () in if rows <> [] then ignore (D.insert_many coll rows); coll
let%fixture a_migration ?(how = At_start) ?(compatible = false) ?(date = "2026-12-26") name body = register ~date ~file:("migrations/" ^ name ^ ".ml") ~written:"1" ~how ~compatible body
let%fixture prices coll = List.map (fun row -> B.get_int row "price") (D.find coll (Backend.query ~sort:(B.doc [ ("_id", B.int 1) ]) ()))
let%fixture in_cents row = match B.get_int row "euros" with Some e -> [ set [ ("price", B.int (100 * e)) ]; unset [ "euros" ] ] | None -> []

(* A program that starts, with only what [migrations] register. *)
let%fixture starts ?(accept_newer = false) migrations =
  forget ();
  migrations ();
  let clock = Hand_clock.clock (Hand_clock.make 0.) in
  match at_start ~clock ~accept_newer with () -> "" | exception Stop why -> why

let%fixture production f = Hunt_unit.with_env [ (Paw.Setting.name "ENV", "production") ] f

let%test_unit "a migration runs once, changes the rows that it has something for, and those of any kind of _id" =
  Hand_clock.serving @@ fun _sw ->
  let coll = shelf [ is ("euros", B.int 3) 1; is ("name", B.str "of no price") 2; B.doc [ ("_id", B.int 7); ("euros", B.int 4) ]; B.doc [ ("_id", B.oid "0123456789abcdef01234567"); ("euros", B.int 5) ] ] in
  let times = ref 0 in
  let program () = a_migration "cents" (fun () -> incr times; each "shelf" in_cents) in
  Hunt_unit.check "it starts" (starts program = "" && starts program = "");
  Hunt_unit.check "once" (!times = 1);
  Hunt_unit.check "all of them" (prices coll = [ Some 400; Some 300; None; Some 500 ] && D.count coll (B.doc [ ("euros", B.doc [ ("$exists", B.bool true) ]) ]) = 0)

let%test_unit "they run in the order of their dates, and what belongs to the code after them, each time" =
  Hand_clock.serving @@ fun _sw ->
  let said = ref [] in
  let say what () = said := what :: !said in
  let program () = ensure ~file:"plans.ml" "the plans" (say "plans"); a_migration ~date:"2026-12-27" "a" (say "second"); a_migration "b" (say "first") in
  ignore (starts program);
  ignore (starts program);
  Hunt_unit.check_eq ~show:(String.concat " ") "in this order" ~expected:[ "first"; "second"; "plans"; "plans" ] ~got:(List.rev !said)

let%test_unit "one that fails names the row, leaves nothing behind, and keeps the program from starting" =
  Hand_clock.serving @@ fun _sw ->
  let coll = shelf (List.init 500 (is ("euros", B.int 1))) in
  let careful row = if B.get_string row "_id" = Some "0321" then failwith "it has no currency" else in_cents row in
  let program () = a_migration "cents" (fun () -> each "shelf" careful) in
  Hunt_unit.check_eq ~show:Fun.id "why" ~expected:{|the migration cents failed, and nothing of it was kept. shelf "0321": it has no currency|} ~got:(starts program);
  Hunt_unit.check "nothing changed" (List.for_all Option.is_none (prices coll));
  Hunt_unit.check "with a better one it goes on" (starts (fun () -> a_migration "cents" (fun () -> each "shelf" in_cents)) = "" && List.for_all (( = ) (Some 100)) (prices coll))

let%test_unit "a program that is older than its data does not start, unless that does no harm or somebody says so" =
  Hand_clock.serving @@ fun _sw ->
  production @@ fun () ->
  let nothing () = () in
  let old () = a_migration "old" nothing in
  let new_ () = old (); a_migration ~date:"2027-01-05" "new" nothing in
  Hunt_unit.check "the newer one starts" (starts new_ = "");
  Hunt_unit.check "the older one does not" (Hunt_unit.contains (starts old) {|"2027-01-05 new"|});
  Hunt_unit.check "nor one without any" (starts nothing <> "");
  Hunt_unit.check "but when it is told to" (starts ~accept_newer:true old = "");
  Hunt_unit.check "one that is renamed does not run twice" (Hunt_unit.contains (starts (fun () -> a_migration "other" nothing; a_migration ~date:"2027-01-05" "new" nothing)) {|"2026-12-26 old"|});
  Hunt_unit.check "an old one may be deleted" (starts (fun () -> a_migration ~date:"2027-01-05" "new" nothing) = "");
  let compatible () = new_ (); a_migration ~compatible:true ~date:"2027-02-01" "index" nothing in
  Hunt_unit.check "one that is compatible keeps nobody out" (starts compatible = "" && starts new_ = "")

let%test_unit "beside the server it goes in portions, and on from where it was" =
  Hand_clock.serving @@ fun _sw ->
  let coll = shelf (List.init 500 (is ("euros", B.int 1))) and seen = ref 0 and stops_at = ref 450 in
  let counted row = incr seen; if !seen = !stops_at then failwith "the power went" else in_cents row in
  forget ();
  a_migration ~how:In_the_background "cents" (fun () -> each "shelf" counted);
  let hand = Hand_clock.make 0. in
  let run () =
    Eio.Fiber.first (fun () -> in_the_background ~clock:(Hand_clock.clock hand)) (fun () -> while true do Hand_clock.after hand 1. done)
  in
  Hunt_unit.check "the start does not wait for it" (starts ignore = "" && !seen = 0);
  a_migration ~how:In_the_background "cents" (fun () -> each "shelf" counted);
  run ();
  Hunt_unit.check "what was done stays" (List.length (List.filter Option.is_some (prices coll)) = 400 && is_pending ());
  stops_at := 0;
  run ();
  Hunt_unit.check "all is done, and nothing twice" (List.for_all (( = ) (Some 100)) (prices coll) && !seen = 450 + 100 && not (is_pending ()))

let%test_unit "one by hand runs when it is told to, and with --dry only says what it would do" =
  Hand_clock.serving @@ fun _sw ->
  let coll = shelf [ is ("euros", B.int 1) 1; is ("euros", B.int 2) 2 ] in
  Hunt_unit.check "not at the start" (starts (fun () -> a_migration ~how:By_hand "cents" (fun () -> each "shelf" in_cents)) = "" && prices coll = [ None; None ]);
  let by_hand = by_hand ~clock:(Hand_clock.clock (Hand_clock.make 0.)) in
  Hunt_unit.check "dry" (by_hand ~dry:true "cents" = Ok "cents: changed 2 in shelf, but only to try it: all is as before" && prices coll = [ None; None ]);
  Hunt_unit.check "in earnest" (by_hand ~dry:false "cents" = Ok "cents: changed 2 in shelf" && prices coll = [ Some 100; Some 200 ]);
  Hunt_unit.check "a name that is none" (by_hand ~dry:false "sense" = Error "there is no migration sense. By hand run: cents")
