type server = { number : int; fork : Forks.fork }
type running = { number : int; pid : int option; status : Unix.process_status option }
type t = { parent : Forks.t; mutable server : server option; mutable ending : Forks.fork list; mutable next : int }

let create parent = { parent; server = None; ending = []; next = 1 }
let step t = t.ending <- List.filter (fun fork -> Forks.status fork = None) t.ending
let is_starting t = step t; t.ending <> []

(* One after the other: a database on disk is for one server at a time. But only the last module of an app serves, and all others can be run while the one from
   before still ends. *)
let start t ~folder ~settings files =
  Option.iter (fun (server : server) -> Forks.stop server.fork; t.ending <- server.fork :: t.ending) t.server;
  step t;
  t.server <- Some { number = t.next; fork = Forks.fork t.parent ~after:t.ending ~folder ~settings files };
  t.next <- t.next + 1

let running t = Option.map (fun (server : server) -> { number = server.number; pid = Forks.pid server.fork; status = Forks.status server.fork }) t.server
let said t = Option.fold ~none:"" ~some:(fun server -> Forks.said server.fork) t.server
let stop t = Option.iter (fun server -> Forks.stop server.fork) t.server

let%test_unit "there is never more than one server, and the last word counts [budget 4s: compiles some programs]" =
  Hunt_unit.with_files [] @@ fun folder ->
  let folder = Unix.realpath folder in
  let ocamlc = String.trim (let from = Unix.open_process_in "command -v ocamlc.opt || command -v ocamlc" in Fun.protect ~finally:(fun () -> ignore (Unix.close_process_in from)) (fun () -> In_channel.input_all from)) in
  let compile name text =
    let file = Filename.concat folder (name ^ ".ml") in
    Out_channel.with_open_bin file (fun out -> output_string out text);
    if Sys.command (Filename.quote_command ocamlc [ "-I"; "+unix"; "-c"; file ]) <> 0 then failwith name;
    Filename.concat folder (name ^ ".cmo")
  in
  let early = compile "early" "let () = close_out (open_out (\"early-\" ^ Sys.getenv \"NAME\"))" in
  (* it takes its time to end, and says so when there is another one *)
  let server =
    compile "server"
      "let there = try In_channel.with_open_bin \"who\" (fun file -> Unix.kill (int_of_string (In_channel.input_all file)) 0; true) with _ -> false\n\
       let () = Out_channel.with_open_bin \"who\" (fun file -> output_string file (string_of_int (Unix.getpid ())))\n\
       let () = Sys.set_signal Sys.sigterm (Signal_handle (fun _ -> while not (Sys.file_exists \"early-three\") do Unix.sleepf 0.001 done; exit 0))\n\
       let () = print_string ((if there then \"too early \" else \"\") ^ Sys.getenv \"NAME\" ^ \".\"); flush stdout; while true do Unix.sleepf 0.01 done"
  in
  let parent = Result.get_ok (Forks.start ~ocamlc ~folder:(Filename.concat folder "parent") ~stubs:[] ~settings:[] []) in
  let t = create parent in
  Fun.protect ~finally:(fun () -> Forks.close parent) @@ fun () ->
  let rec until what = if not (what ()) then (ignore (Unix.select (Forks.waiting parent) [] [] 0.1); Forks.step parent; step t; until what) in
  let is_alive pid = match Unix.kill pid 0 with () -> true | exception Unix.Unix_error _ -> false in
  let start name = start t ~folder ~settings:[ ("NAME", name) ] [ early; server ] in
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
