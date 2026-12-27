type change = { file : string; number : int; mutable is_named : bool; mutable by : string list }
type call = { session : string; call : string; files : string list; since : int; began : float }
type t = { mutable number : int; mutable calls : call list; latest : (string, change) Hashtbl.t; answered : (string, int) Hashtbl.t }

let create () = { number = 0; calls = []; latest = Hashtbl.create 64; answered = Hashtbl.create 8 }
let file change = change.file
let by change = change.by

let saved t file =
  let sessions is_its = List.sort_uniq compare (List.filter_map (fun call -> if is_its call then Some call.session else None) t.calls) in
  let named = sessions (fun call -> List.mem file call.files) in
  t.number <- t.number + 1;
  let change = { file; number = t.number; is_named = named <> []; by = (if named = [] then sessions (fun call -> call.files = []) else named) } in
  Hashtbl.replace t.latest file change;
  change

(* A person can refuse a call, and then no harness says that it is over. None runs for so long. *)
let longest = 900.

let began t ~now ~session ~call files =
  t.calls <- { session; call; files; since = t.number; began = now } :: List.filter (fun call -> now -. call.began < longest) t.calls

let ended t ~session ~call files =
  let is_it one = one.session = session && one.call = call in
  let announced = List.find_opt is_it t.calls in
  (* two that are called the same end one after the other *)
  let rec without = function [] -> [] | one :: rest -> if is_it one then rest else one :: without rest in
  t.calls <- without t.calls;
  let since = match announced with Some call -> call.since | None -> Option.value (Hashtbl.find_opt t.answered session) ~default:0 in
  let claim ~is_named (change : change) =
    if change.number > since && not change.is_named then begin
      change.is_named <- is_named;
      change.by <- (if is_named then [ session ] else List.sort_uniq compare (session :: change.by))
    end
  in
  if files <> [] then List.iter (fun file -> Option.iter (claim ~is_named:true) (Hashtbl.find_opt t.latest file)) files
  else if announced = None && Hashtbl.mem t.answered session then Hashtbl.iter (fun _ -> claim ~is_named:false) t.latest;
  Hashtbl.replace t.answered session t.number

let leaves t ~session = t.calls <- List.filter (fun call -> call.session <> session) t.calls

let%test "shells that run at once share what is saved, an edit has its own, and a program behind them is nobody" =
  let t = create () in
  let began session call files = began t ~now:0. ~session ~call files and ended session call = ended t ~session ~call [] in
  began "a" "1" [];
  began "a" "2" [];
  began "b" "3" [];
  let both = saved t "both" in
  began "c" "4" [ "only" ];
  let only = saved t "only" in
  ended "a" "1";
  ended "b" "3";
  let one = saved t "one" in
  ended "a" "2";
  ended "c" "4";
  by both = [ "a"; "b" ] && by only = [ "c" ] && by one = [ "a" ] && by (saved t "behind") = []

let%test "who names a file when it is done has written it, and not the shell that ran meanwhile" =
  let t = create () in
  began t ~now:0. ~session:"shell" ~call:"1" [];
  let change = saved t "page" in
  let before = by change in
  ended t ~session:"edit" ~call:"2" [ "page" ];
  before = [ "shell" ] && by change = [ "edit" ]

let%test "a call ends the one that it is, though another session calls its own the same" =
  let t = create () in
  List.iter (fun (session, call) -> began t ~now:0. ~session ~call []) [ ("a", "1"); ("a", "2"); ("b", "1") ];
  ended t ~session:"a" ~call:"2" [];
  let both = saved t "x" in
  ended t ~session:"b" ~call:"1" [];
  let one = saved t "y" in
  by both = [ "a"; "b" ] && by one = [ "a" ]

let%test "a harness that announces nothing is asked what came since it was answered" =
  let t = create () in
  let of_a_person = saved t "before" in
  ended t ~session:"a" ~call:"" [];
  let its = saved t "its" in
  ended t ~session:"a" ~call:"" [];
  by of_a_person = [] && by its = [ "a" ]

let%test "a call that was refused is over with its turn, or when no call takes so long" =
  let t = create () in
  began t ~now:0. ~session:"a" ~call:"1" [];
  leaves t ~session:"a";
  let after_turn = saved t "x" in
  began t ~now:0. ~session:"a" ~call:"2" [];
  began t ~now:(longest +. 1.) ~session:"b" ~call:"3" [];
  by after_turn = [] && by (saved t "y") = [ "b" ]
