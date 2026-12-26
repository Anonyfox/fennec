module D = Fennec_data
module B = Bson

let seeds : (string * (unit -> unit)) list ref = ref []
let register ~file seed = seeds := !seeds @ [ (file, seed) ]

type database = Empty | Has_something | Nobody_asks

let note () = D.collection ~name:"_fennec_seeds" ()
let the_note = B.doc [ ("_id", B.str "seeds") ]
let noted () = D.find_one (note ()) (Burrow_core.Backend.query ~selector:the_note ())
let note_that fields = ignore (D.update (note ()) ~upsert:true the_note (B.doc [ ("$set", B.doc fields) ]))

(* leases say who is at work now *)
let all () = List.filter (( <> ) "_fennec_leases") (D.collection_names ())
let is_empty () = List.for_all (fun name -> String.starts_with ~prefix:"_fennec" name || D.estimated_count (D.collection ~name ()) = 0) (all ())
let empty_it () = List.iter (fun name -> ignore (D.remove (D.collection ~name ()) (B.doc []))) (all ())

let look () =
  if !seeds = [] || not (D.is_there ()) then Nobody_asks
  else
    let begin_ () = note_that [ ("done", B.bool false) ]; Empty in
    match noted () with
    | Some note when B.get_bool note "done" = Some false -> empty_it (); begin_ ()
    | None when is_empty () -> begin_ ()
    | _ -> Has_something

let files note = List.filter_map (function B.String file -> Some file | _ -> None) (Option.value (B.get_list note "files") ~default:[])
let done_with files = note_that [ ("done", B.bool true); ("files", B.array (List.map B.str files)) ]

let fill = function
  | Nobody_asks -> ()
  | Empty ->
    List.iter
      (fun (file, seed) ->
        try seed () with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e ->
          let why = match e with Failure why -> why | e -> Printexc.to_string e in
          empty_it ();
          raise (Migration.Stop (Printf.sprintf "%s failed, and the database is empty again. %s" file why)))
      !seeds;
    done_with (List.map fst !seeds)
  | Has_something ->
    (* said once *)
    let known = Option.fold ~none:[] ~some:files (noted ()) in
    (match List.filter (fun (file, _) -> not (List.mem file known)) !seeds with
    | [] -> ()
    | fresh ->
      let fresh = List.map fst fresh in
      Printf.eprintf "fennec: %s has not run: this database has something in it already. `fennec clean --db` begins with an empty one.\n%!" (String.concat ", " fresh);
      done_with (known @ fresh))

let%fixture things () = D.collection ~name:"things" ()
let%fixture how_many () = D.count (things ()) (B.doc [])
let%fixture add what () = ignore (D.insert (things ()) (B.doc [ ("what", B.str what) ]))
let%fixture starts ?(meanwhile = ignore) several = seeds := []; List.iter (fun (file, seed) -> register ~file seed) several; let database = look () in meanwhile (); fill database

let%test_unit "an empty database is filled once, also if there is nothing left of it later" =
  Hand_clock.serving @@ fun _sw ->
  let app = [ ("seed/a.ml", add "a"); ("seed/b.ml", add "b") ] in
  starts ~meanwhile:(add "by a migration") app;
  Hunt_unit.check "filled" (how_many () = 3);
  starts app;
  Hunt_unit.check "once" (how_many () = 3);
  ignore (D.remove (things ()) (B.doc []));
  starts app;
  Hunt_unit.check "and stays empty" (how_many () = 0)

let%test_unit "one that has something in it is left alone" =
  Hand_clock.serving @@ fun _sw -> add "mine" (); starts [ ("seed/a.ml", add "a") ]; Hunt_unit.check "as it was" (how_many () = 1)

let%test_unit "one that fails, or is stopped, leaves nothing, and begins again" =
  Hand_clock.serving @@ fun _sw ->
  let fails () = add "half" (); failwith "no such card" in
  let why = match starts [ ("seed/a.ml", add "a"); ("seed/b.ml", fails) ] with () -> "" | exception Migration.Stop why -> why in
  Hunt_unit.check_eq ~show:Fun.id "why" ~expected:"seed/b.ml failed, and the database is empty again. no such card" ~got:why;
  Hunt_unit.check "nothing" (how_many () = 0);
  (try starts [ ("seed/a.ml", fun () -> add "a" (); raise (Eio.Cancel.Cancelled Exit)) ] with Eio.Cancel.Cancelled _ -> ());
  Hunt_unit.check "what a server left that was stopped" (how_many () = 1);
  starts [ ("seed/a.ml", add "a") ];
  Hunt_unit.check "is gone with the next one" (how_many () = 1)
