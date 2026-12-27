type server = { number : int; fork : Forks.fork }
type running = { number : int; pid : int option; status : Unix.process_status option }
type t = { parent : Forks.t; mutable wanted : (unit -> Forks.fork) option; mutable server : server option; mutable next : int }

let create parent = { parent; wanted = None; server = None; next = 1 }
let is_starting t = t.wanted <> None
let has_ended server = Forks.status server.fork <> None

(* one after the other: a database on disk is for one server at a time *)
let step t =
  match (t.wanted, t.server) with
  | None, _ -> ()
  | Some _, Some server when not (has_ended server) -> Forks.stop server.fork
  | Some fork, _ ->
    t.wanted <- None;
    t.server <- Some { number = t.next; fork = fork () };
    t.next <- t.next + 1

let start t ~folder ~settings files = t.wanted <- Some (fun () -> Forks.fork t.parent ~folder ~settings files); step t
let running t = Option.map (fun (server : server) -> { number = server.number; pid = Forks.pid server.fork; status = Forks.status server.fork }) t.server
let said t = Option.fold ~none:"" ~some:(fun server -> Forks.said server.fork) t.server
let stop t = t.wanted <- None; Option.iter (fun server -> Forks.stop server.fork) t.server

let%test_unit "there is never more than one server, and the last word counts [budget 4s: compiles some programs]" =
  Hunt_unit.with_files [] @@ fun folder ->
  let folder = Unix.realpath folder in
  let ocamlc = String.trim (let from = Unix.open_process_in "command -v ocamlc.opt || command -v ocamlc" in Fun.protect ~finally:(fun () -> ignore (Unix.close_process_in from)) (fun () -> In_channel.input_all from)) in
  let file = Filename.concat folder "server.ml" in
  Out_channel.with_open_bin file (fun out -> output_string out "let () = print_string (Sys.getenv \"NAME\" ^ \".\"); flush stdout; while true do Unix.sleep 1 done");
  if Sys.command (Filename.quote_command ocamlc [ "-I"; "+unix"; "-c"; file ]) <> 0 then failwith "server";
  let parent = Result.get_ok (Forks.start ~ocamlc ~folder:(Filename.concat folder "parent") ~stubs:[] ~settings:[] []) in
  let t = create parent in
  Fun.protect ~finally:(fun () -> Forks.close parent) @@ fun () ->
  let rec until what = if not (what ()) then (ignore (Unix.select (Forks.waiting parent) [] [] 0.1); Forks.step parent; step t; until what) in
  let is_alive pid = match Unix.kill pid 0 with () -> true | exception Unix.Unix_error _ -> false in
  let start name = start t ~folder ~settings:[ ("NAME", name) ] [ Filename.concat folder "server.cmo" ] in
  let up () = let heard = Buffer.create 20 in until (fun () -> Buffer.add_string heard (said t); String.contains (Buffer.contents heard) '.'); Buffer.contents heard in
  start "one";
  Hunt_unit.check_eq ~show:Fun.id "the first" ~expected:"one." ~got:(up ());
  let first = Option.get (Option.get (running t)).pid in
  start "two";
  Hunt_unit.check "not before the other one has ended" (is_starting t);
  start "three";
  until (fun () -> not (is_starting t));
  Hunt_unit.check "and it has" (not (is_alive first));
  Hunt_unit.check_eq ~show:Fun.id "the last that was wanted" ~expected:"three." ~got:(up ());
  stop t;
  until (fun () -> (Option.get (running t)).status <> None);
  Hunt_unit.check "stopped, and nothing begins" (not (is_starting t))
