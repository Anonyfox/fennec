module D = Fennec_data
module B = Bson

exception Lost

let () = Printexc.register_printer (function Lost -> Some "another server has taken this over, since this one had not been heard of" | _ -> None)

let patience = 15.
let coll () = D.collection ~name:"_fennec_leases" ()

(* where whoever has it runs. A number of a process says something only on its own machine, and in a container not even there *)
let here () = Printf.sprintf "%s %d" (Unix.gethostname ()) (Unix.getpid ())

let is_gone place =
  Paw.Setting.is_dev ()
  && match String.split_on_char ' ' place with
     | [ host; pid ] when host = Unix.gethostname () -> (
       match Option.map (fun pid -> Unix.kill pid 0) (int_of_string_opt pid) with exception Unix.Unix_error (ESRCH, _, _) -> true | _ -> false)
     | _ -> false

let%test "a process that is there is not gone, and of one on another machine nobody knows" =
  let gone = Unix.(create_process "true" [| "true" |] stdin stdout stderr) in
  let rec ended () = try ignore (Unix.waitpid [] gone) with Unix.Unix_error (EINTR, _, _) -> ended () in
  ended ();
  is_gone (Printf.sprintf "%s %d" (Unix.gethostname ()) gone) && (not (is_gone (here ()))) && not (is_gone (Printf.sprintf "elsewhere.example %d" gone))

let held name who = B.doc [ ("_id", B.str name); ("who", B.str who) ]

(* [seen] is what the other one had counted to, and since when we know that *)
let rec take ~clock ~waiting name who seen =
  let coll = coll () in
  match D.insert coll (B.doc [ ("_id", B.str name); ("who", B.str who); ("where", B.str (here ())); ("count", B.int 0) ]) with
  | _ -> ()
  | exception Burrow_core.Refused.Refused (n, _) when n = Burrow_core.Refused.duplicate_key -> (
    match D.find_one coll (Burrow_core.Backend.query ~selector:(B.doc [ ("_id", B.str name) ]) ()) with
    | None -> take ~clock ~waiting name who seen
    | Some other ->
      let now = Eio.Time.now clock in
      let seen = match seen with Some (count, since) when B.same count other -> (count, since) | _ -> (other, now) in
      let silent = now -. snd seen >= patience || is_gone (Option.value (B.get_string other "where") ~default:"") in
      (* of those who wait one gets it: it has to be still as it was *)
      if silent && D.remove coll other = 1 then take ~clock ~waiting name who None
      else begin
        waiting ();
        Eio.Time.sleep clock 0.5;
        take ~clock ~waiting:ignore name who (Some seen)
      end)

let rec count_on ~clock name who ~last =
  Eio.Time.sleep clock (patience /. 5.);
  match D.update (coll ()) (held name who) (B.doc [ ("$inc", B.doc [ ("count", B.int 1) ]) ]) with
  | 1 -> count_on ~clock name who ~last:(Eio.Time.now clock)
  | _ -> raise Lost
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ when Eio.Time.now clock -. last < patience *. 0.8 -> count_on ~clock name who ~last
  | exception _ -> raise Lost

let hold ~clock ?(waiting = ignore) name f =
  let who = Burrow_core.Query.Id.random_id () in
  take ~clock ~waiting name who None;
  let still () = if D.count (coll ()) (held name who) = 0 then raise Lost in
  let give_back () = Eio.Cancel.protect (fun () -> try ignore (D.remove (coll ()) (held name who)) with _ -> ()) in
  Fun.protect ~finally:give_back @@ fun () -> Eio.Fiber.first (fun () -> f still) (fun () -> count_on ~clock name who ~last:(Eio.Time.now clock))

let%fixture on_a_clock f = Hand_clock.serving @@ fun _sw -> let hand = Hand_clock.make 0. in f hand (Hand_clock.clock hand)

let%test_unit "one has it, the next one waits until it is given back, also by whoever raised" =
  on_a_clock @@ fun hand clock ->
  let said = ref [] in
  let say what = said := what :: !said in
  Eio.Fiber.all
    [ (fun () -> try hold ~clock "x" (fun _ -> say "a begins"; Eio.Time.sleep clock 60.; say "a raises"; raise Exit) with Exit -> ());
      (fun () -> hold ~clock ~waiting:(fun () -> say "b waits") "x" (fun _ -> say "b begins"));
      (fun () -> hold ~clock "y" (fun _ -> say "y is another"));
      (fun () -> for _ = 1 to 62 do Hand_clock.after hand 1. done) ];
  Hunt_unit.check_eq ~show:(String.concat ", ") "in this order" ~expected:[ "a begins"; "b waits"; "y is another"; "a raises"; "b begins" ] ~got:(List.rev !said)

let%test_unit "who is not heard of loses it, and notices" =
  on_a_clock @@ fun hand clock ->
  let elsewhere = B.doc [ ("_id", B.str "x"); ("who", B.str "z"); ("where", B.str "elsewhere.example 1"); ("count", B.int 7) ] in
  ignore (D.insert (coll ()) elsewhere);
  let since = ref 0. and ended = ref "" in
  Eio.Fiber.both
    (fun () ->
      try hold ~clock "x" (fun still ->
          since := Eio.Time.now clock;
          still ();
          ignore (D.update (coll ()) (B.doc []) (B.doc [ ("$set", B.doc [ ("who", B.str "z") ]) ]));
          (match still () with () -> () | exception Lost -> ended := "asked, ");
          Eio.Time.sleep clock 1000.)
      with Lost -> ended := !ended ^ "told")
    (fun () -> for _ = 1 to 40 do Hand_clock.after hand 0.5 done);
  Hunt_unit.check "after its time, and not before" (!since >= patience && !since < patience +. 2.);
  Hunt_unit.check_eq ~show:Fun.id "the one that lost it" ~expected:"asked, told" ~got:!ended
