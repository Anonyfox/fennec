(* agents.exe [--areas N] [--apps N] [--rounds N] [--fennec PROGRAM] [--port PORT]: see README.md *)
open Scale

let median times = List.nth (List.sort compare times) (List.length times / 2)
let ms since = (Unix.gettimeofday () -. since) *. 1000.
let has text part = Fennec_dev.Scaffold.subst ~find:part ~repl:"" text <> text

let () =
  let areas = ref 10 and apps = ref 2 and rounds = ref 9 and fennec = ref "fennec" and port = ref 9630 in
  Arg.parse
    [ ("--areas", Arg.Set_int areas, "N areas of twelve modules (10)"); ("--apps", Arg.Set_int apps, "N apps that show them (2)"); ("--rounds", Arg.Set_int rounds, "N calls of each kind (9)");
      ("--fennec", Arg.Set_string fennec, "PROGRAM (fennec)"); ("--port", Arg.Set_int port, "PORT (9630)") ]
    (fun word -> raise (Arg.Bad word)) "What several agents hear of their tools, and how soon.";
  let dir = Printf.sprintf "%s/fennec-scale/agents-%dx%d" (Filename.get_temp_dir_name ()) !areas !apps in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.catch_break true;
  let files = Grown.files ~areas:!areas ~apps:!apps in
  Loop.write dir files;
  let missed = ref 0 in
  let check what is_so said = if not is_so then (incr missed; Printf.printf "NOT SO  %s\n%s\n%!" what said) else Printf.printf "ok      %s\n%!" what in
  let started command input =
    let out, into = Unix.open_process_args !fennec (Array.of_list (!fennec :: "agent" :: command)) in
    output_string into input;
    close_out into;
    (out, into)
  in
  let said (out, into) = let text = In_channel.input_all out in ignore (Unix.close_process (out, into)); text in
  let payload ~session ~call tool about =
    Yojson.Safe.to_string (`Assoc [ ("session_id", `String session); ("cwd", `String dir); ("tool_name", `String tool); ("tool_input", `Assoc about); ("tool_use_id", `String call) ])
  in
  let edit ~session file = payload ~session ~call:file "Edit" [ ("file_path", `String (Filename.concat dir file)) ] in
  let shell ~session call = payload ~session ~call "Bash" [ ("command", `String "true") ] in
  let before call = ignore (said (started [ "mark"; "--quiet" ] call)) in
  let after call = started [ "hook" ] call and leaving session = said (started [ "stop" ] (payload ~session ~call:"" "" [])) in
  let save file text = Fennec_dev.Scaffold.write_file (Filename.concat dir file) text in
  let first file = Option.value (List.assoc_opt file files) ~default:"" in
  let number = ref (int_of_float (Unix.time ()) mod 100_000 * 100) in
  let of_kind area name = List.find (fun (save : Saves.t) -> save.name = name) (Saves.all ~apps:!apps ~area) in
  let changed area name = let save = of_kind area name in incr number; (save.file, save.change !number (first save.file)) in
  let call input work =
    before input;
    work ();
    let began = Unix.gettimeofday () in
    let answer = said (after input) in
    (answer, ms began)
  in
  let rounds what budget ~is_right one =
    let times = List.init !rounds (fun i -> let answer, time = one i in if not (is_right answer) then check what false answer; Unix.sleepf 0.3; time) in
    let time = median times in
    if time > budget then incr missed;
    Printf.printf "%-52s %4.0f ms of %.0f\n%!" what time budget
  in
  let is_silent = ( = ) "" in
  (* ---- nobody has started one ---- *)
  let dev option = ignore (Sys.command (Printf.sprintf "cd %s && %s dev %s > /dev/null" (Filename.quote dir) (Filename.quote !fennec) option)) in
  let agent_file name = Loop.read (Filename.concat dir (".fennec/agent/" ^ name)) in
  let is_ready () = has (agent_file "events.jsonl") "\"kind\":\"ready\"" in
  let forget name = try Sys.remove (Filename.concat dir (".fennec/agent/" ^ name)) with Sys_error _ -> () in
  dev "--stop";
  let file, text = changed 0 "component, text" in
  let at_rest, _ = call (edit ~session:"A" file) (fun () -> save file text) in
  check "one that a person has ended is not started" (at_rest = "") at_rest;
  List.iter forget [ "stopped"; "events.jsonl"; "status" ];
  before (edit ~session:"A" file);
  before (edit ~session:"B" file);
  let a = after (edit ~session:"A" file) and b = after (edit ~session:"B" file) in
  let a = said a and b = said b in
  check "an edit starts one" (has a "has been started" || has b "has been started") (a ^ b);
  check "that gets ready" (Loop.until ~limit:300. is_ready) (agent_file "output.txt");
  let file, text = changed 1 "component, text" in
  let heard, _ = call (edit ~session:"A" file) (fun () -> save file text) in
  check "and tells what comes of the next one, and where the app runs" (has heard "tests" && has heard "http://localhost:") heard;
  let pid = agent_file "status" in
  let c, _ = call (edit ~session:"C" "test/notes.txt") (fun () -> save "test/notes.txt" "c") in
  check "nobody starts another one" (c = "" && agent_file "status" = pid) c;
  (* ---- a second project, or a second worktree of this one ---- *)
  let beside = dir ^ "-beside" in
  Loop.write beside files;
  let in_beside option = ignore (Sys.command (Printf.sprintf "cd %s && %s dev %s" (Filename.quote beside) (Filename.quote !fennec) option)) in
  let port_of project =
    let line = List.find_opt (String.starts_with ~prefix:"port=") (String.split_on_char '\n' (Loop.read (Filename.concat project ".fennec/agent/status"))) in
    Option.bind line (fun line -> int_of_string_opt (String.sub line 5 (String.length line - 5)))
  in
  let answers port = match Loop.get ~port "/" with status, _ -> status > 0 | exception _ -> false in
  in_beside "--until-idle > /dev/null 2>&1 &";
  let both () = match (port_of dir, port_of beside) with Some here, Some there -> here <> there && answers here && answers there | _ -> false in
  check "one of another project has its own address, and takes nothing away" (Loop.until ~limit:300. both && agent_file "status" = pid) (Loop.read (Filename.concat beside ".fennec/agent/output.txt"));
  in_beside "--stop > /dev/null";
  dev "--stop";
  check "it ends when it is told" (Loop.until ~limit:20. (fun () -> not (has (agent_file "events.jsonl") "\"kind\":\"ready\"") || has (agent_file "events.jsonl") "stopped")) (agent_file "output.txt");
  (* ---- one that somebody has typed ---- *)
  Loop.write dir files;
  let loop = Loop.start ~fennec:!fennec ~dir ~port:!port () in
  (* [exit] would not wait for what is behind it *)
  at_exit (fun () -> Loop.stop loop; Loop.write dir files);
  rounds "an edit, and what came of it" 120. ~is_right:(fun said -> has said "tests") (fun i ->
      let file, text = changed (i mod !areas) "component, text" in
      call (edit ~session:"A" file) (fun () -> save file text));
  rounds "an edit from which nothing is built" 40. ~is_right:is_silent (fun i -> call (edit ~session:"A" "test/notes.txt") (fun () -> save "test/notes.txt" (string_of_int i)));
  rounds "a shell that only reads" 40. ~is_right:is_silent (fun i -> call (shell ~session:"A" (string_of_int i)) ignore);
  rounds "a shell that writes" 120. ~is_right:(fun said -> has said "tests") (fun i ->
      let file, text = changed (i mod !areas) "component, text" in
      call (shell ~session:"A" ("w" ^ string_of_int i)) (fun () -> save file text));
  Unix.sleepf 0.5;
  (* two at once: A breaks a file while B changes another one *)
  let broken, wrong = changed 0 "component, wrong type" and other, fine = changed 1 "component, text" in
  let a = edit ~session:"A" broken and b = edit ~session:"B" other in
  before a;
  before b;
  save broken wrong;
  save other fine;
  let a_hears = after a and b_hears = after b in
  let a_hears = said a_hears and b_hears = said b_hears in
  check "who broke a file hears of it in full" (has a_hears "build failed" && has a_hears (Filename.basename broken) && not (has a_hears "not yours")) a_hears;
  check "the other one hears that it is not its own" (has b_hears "not yours") b_hears;
  let b_leaves = leaving "B" and a_leaves = leaving "A" in
  check "the other one can go" (b_leaves = "") b_leaves;
  check "who broke it is kept" (has a_leaves "block" && has a_leaves (Filename.basename broken)) a_leaves;
  check "and once" (leaving "A" = "") "";
  let repaired, _ = call a (fun () -> save broken (first broken)) in
  check "that it is repaired is said" (has repaired "fixed since your last verdict") repaired;
  let b_reads, time = call (shell ~session:"B" "r") ignore in
  check "nobody is told of what others do right" (b_reads = "" || has b_reads "fixed since") b_reads;
  check "nor waits for it" (time < 40.) (Printf.sprintf "%.0f ms" time);
  (* a person saves, no agent does *)
  save broken wrong;
  Unix.sleepf 0.7;
  let a_reads, _ = call (shell ~session:"A" "p") ignore and b_reads, _ = call (shell ~session:"B" "p") ignore in
  check "what a person has broken both hear" (has a_reads "build failed" && has b_reads "build failed") (a_reads ^ b_reads);
  check "and it keeps nobody" (leaving "A" = "" && leaving "B" = "") "";
  save broken (first broken);
  Unix.sleepf 0.5;
  Printf.printf "\n%d not as they should be\n" !missed;
  if !missed > 0 then exit 1
