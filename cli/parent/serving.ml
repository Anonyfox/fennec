type app = { folder : string; settings : (string * string) list; its_own : (string * string) list; files : string list; settled : working_on:string list -> string list }

(* a parent with what is settled of the app *)
type stage = { parent : Forks.t; has : (string, unit) Hashtbl.t; settings : (string * string) list }
type server = { number : int; fork : Forks.fork; of_ : Forks.t }
type running = { number : int; pid : int option; status : Unix.process_status option }

type t = {
  root : Forks.t;
  mutable stage : stage option;
  mutable left : Forks.t list; (* their server has to end first *)
  mutable recent : string list; (* what was worked on last, the newest first *)
  mutable wanted : app option;
  mutable server : server option;
  mutable next : int;
}

(* Whoever goes back and forth between so many files never waits for more than these. *)
let most_recent = 12

let create root = { root; stage = None; left = []; recent = []; wanted = None; server = None; next = 1 }

let leave_stage t = Option.iter (fun stage -> t.left <- stage.parent :: t.left; t.stage <- None) t.stage
let listen t sockets = Forks.listen t.root sockets; leave_stage t

let changed t files =
  let others = List.filter (fun file -> not (List.mem file files)) t.recent in
  t.recent <- List.filteri (fun i _ -> i < max most_recent (List.length files)) (files @ others);
  match t.stage with Some stage when List.exists (Hashtbl.mem stage.has) files -> leave_stage t | Some _ | None -> ()

let is_starting t = t.wanted <> None

let make_stage t (app : app) =
  let settled = app.settled ~working_on:t.recent in
  let has = Hashtbl.create 256 in
  List.iter (fun file -> Hashtbl.replace has file ()) settled;
  { parent = Forks.further t.root ~folder:app.folder ~settings:app.settings settled; has; settings = app.settings }

let has_ended server = Forks.status server.fork <> None

let fork t of_ (app : app) files =
  t.wanted <- None;
  t.server <- Some { number = t.next; fork = Forks.fork of_ ~folder:app.folder ~settings:(app.settings @ app.its_own) files; of_ };
  t.next <- t.next + 1

(* one after the other: a database on disk is for one server at a time *)
let once_alone t go =
  match t.server with
  | Some server when not (has_ended server) -> Forks.stop server.fork
  | Some _ | None -> go ()

let rec go_on t (app : app) =
  match t.stage with
  | Some stage when stage.settings <> app.settings -> leave_stage t; go_on t app
  | None -> t.stage <- Some (make_stage t app)
  | Some stage -> (
    match Forks.state stage.parent with
    | Loading -> ()
    | Ready -> once_alone t (fun () -> fork t stage.parent app (List.filter (fun file -> not (Hashtbl.mem stage.has file)) app.files))
    (* a module of the app raises, or cannot be copied: a server that loads everything itself says what is wrong, or works *)
    | Broken _ -> once_alone t (fun () -> fork t t.root app app.files))

let start t app = t.wanted <- Some app; go_on t app

let parents t = (t.root :: Option.to_list (Option.map (fun stage -> stage.parent) t.stage)) @ t.left
let waiting t = List.concat_map Forks.waiting (parents t)

let step t =
  List.iter Forks.step (parents t);
  Option.iter (go_on t) t.wanted;
  let is_used parent = match t.server with Some server -> server.of_ == parent && not (has_ended server) | None -> false in
  let used, unused = List.partition is_used t.left in
  t.left <- used;
  List.iter Forks.close unused

let running t = Option.map (fun (server : server) -> { number = server.number; pid = Forks.pid server.fork; status = Forks.status server.fork }) t.server
let said t = Option.fold ~none:"" ~some:(fun server -> Forks.said server.fork) t.server
let stop t = t.wanted <- None; Option.iter (fun server -> Forks.stop server.fork) t.server

let close t =
  stop t;
  leave_stage t;
  List.iter Forks.close t.left;
  t.left <- []

let%test_unit "what nobody works on is loaded once, and there is never more than one server [budget 6s: compiles some programs]" =
  Hunt_unit.with_files [] @@ fun folder ->
  let folder = Unix.realpath folder in
  let read_all command = let from = Unix.open_process_in command in let said = In_channel.input_all from in ignore (Unix.close_process_in from); String.trim said in
  let ocamlc = read_all "command -v ocamlc.opt || command -v ocamlc" in
  let compile name text =
    let file = Filename.concat folder (name ^ ".ml") in
    Out_channel.with_open_bin file (fun out -> output_string out text);
    if Sys.command (Filename.quote_command ocamlc [ "-I"; folder; "-I"; "+unix"; "-c"; file ]) <> 0 then failwith name;
    Filename.concat folder (name ^ ".cmo")
  in
  let settled = compile "settled" "let loaded_by = Unix.getpid ()" in
  let changing text = compile "changing" (Printf.sprintf "let text = %S" text) in
  let file = changing "one" in
  let server = compile "server" "let () = Printf.printf \"%s %d.%!\" Changing.text Settled.loaded_by; while true do Unix.sleep 1 done" in
  let root = Result.get_ok (Forks.start ~ocamlc ~folder:(Filename.concat folder "parent") ~stubs:[] ~settings:[] []) in
  let t = create root in
  Fun.protect ~finally:(fun () -> close t; Forks.close root) @@ fun () ->
  let app = { folder; settings = []; its_own = []; files = [ settled; file; server ]; settled = (fun ~working_on -> List.filter (fun file -> file <> server && not (List.mem file working_on)) [ settled; file ]) } in
  let rec until what = if not (what ()) then (ignore (Unix.select (waiting t) [] [] 0.1); step t; until what) in
  let is_alive pid = match Unix.kill pid 0 with () -> true | exception Unix.Unix_error _ -> false in
  (* its text, who has loaded what is settled, and the process *)
  let next ?(ends = false) changes =
    let before = running t in
    changed t changes;
    start t app;
    let served_meanwhile = ref false and heard = Buffer.create 20 in
    until (fun () -> if is_starting t then served_meanwhile := !served_meanwhile || Option.fold ~none:false ~some:(fun one -> one.status = None && running t = before) before; not (is_starting t));
    let alone = match before with Some { pid = Some pid; _ } -> not (is_alive pid) | _ -> true in
    until (fun () -> Buffer.add_string heard (said t); if ends then (Option.get (running t)).status <> None else String.contains (Buffer.contents heard) '.');
    Hunt_unit.check "the one from before has ended" alone;
    (Buffer.contents heard, !served_meanwhile)
  and loader (said, _) = List.nth (String.split_on_char ' ' said) 1 and text (said, _) = List.hd (String.split_on_char ' ' said) in
  let first = next [ file ] in
  Hunt_unit.check_eq ~show:Fun.id "the first" ~expected:"one" ~got:(text first);
  ignore (changing "two");
  let second = next [ file ] in
  Hunt_unit.check_eq ~show:Fun.id "with the change" ~expected:"two" ~got:(text second);
  Hunt_unit.check_eq ~show:Fun.id "what is settled was not loaded again" ~expected:(loader first) ~got:(loader second);
  ignore (compile "settled" "let loaded_by = Unix.getpid ()\n");
  let third = next [ settled ] in
  Hunt_unit.check "a change in what was settled" (loader third <> loader second);
  Hunt_unit.check "the one from before served until its successor could begin" (snd third);
  ignore (compile "settled" "let loaded_by = if Unix.getpid () > 0 then failwith \"no\" else 0");
  t.recent <- [];
  leave_stage t;
  Hunt_unit.check "what raises is said as the app says it" (Hunt_unit.contains (fst (next ~ends:true [])) "Failure(\"no\")");
  ignore (compile "settled" "let loaded_by = Unix.getpid ()");
  Hunt_unit.check_eq ~show:Fun.id "and it recovers" ~expected:"two" ~got:(text (next [ settled ]));
  stop t;
  until (fun () -> Option.fold ~none:true ~some:(fun one -> one.status <> None) (running t));
  Hunt_unit.check "stopped, and nothing begins" (not (is_starting t))
