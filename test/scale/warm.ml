(* warm.exe [--areas N] [--apps N] [--rounds N] [--only WORDS], or [--steps N] [--seed N] for random saves: how fast the compiler answers by itself, and whether dune makes the same bytes afterwards *)
open Scale

let median times = match List.sort compare times with [] -> nan | sorted -> List.nth sorted (List.length sorted / 2)

let command dir ?(env = "") words =
  let out = Filename.temp_file "fennec" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove out) @@ fun () ->
  let code = Sys.command (Printf.sprintf "cd %s && %s %s > %s 2>&1" (Filename.quote dir) env (Filename.quote_command (List.hd words) (List.tl words)) out) in
  (code, Loop.read out)

let put dir file text =
  let path = Filename.concat dir file in
  match text with Some text -> Fennec_dev.Scaffold.write_file path text | None -> if Sys.file_exists path then Sys.remove path

(* Saves without waiting for what the last one comes to. Every now and then all has to come to rest, and to be as dune has it. *)
let at_random ~dir ~warm ~build ~areas ~apps ~seed steps =
  let model = Steps.start ~areas ~apps ~seed in
  let random = Random.State.make [| seed; 1 |] in
  let latest = ref None and since = ref [] and compared = ref 0 and different = ref 0 and unknown = ref 0 in
  let work limit =
    let until = Unix.gettimeofday () +. limit and served = Fennec_loop.Warm.served warm in
    let rec go () =
      (match Fennec_loop.Warm.step warm with Some answer -> latest := Some answer | None -> ());
      ignore (Fennec_loop.Served.step served);
      let left = until -. Unix.gettimeofday () in
      if left > 0. && (Fennec_loop.Warm.is_working warm || Fennec_loop.Served.is_working served) then (ignore (Unix.select (Fennec_loop.Warm.waiting warm @ Fennec_loop.Served.waiting served) [] [] left); go ())
    in
    go ()
  in
  let compare_all () =
    work 60.;
    (* what it does not know it does not speak of *)
    if not (Fennec_loop.Warm.is_behind warm) then begin
      if Fennec_loop.(Warm.is_working warm || Served.is_working (Warm.served warm)) then failwith "it does not come to an end";
      let code, said = build () in
      let ours = match !latest with Some { wrong; _ } -> Steps.wrong_files (String.concat "\n" (List.map (fun (w : Fennec_loop.Side.wrong) -> w.said) wrong)) | None -> [] in
      let theirs = Steps.wrong_files said in
      let bytes = if code = 0 then List.filter (fun (_, same) -> not same) (Fennec_loop.Warm.agrees warm) else [] in
      incr compared;
      (* while something is wrong in what the pages stand on, dune does not look at them *)
      let is_page file = String.starts_with ~prefix:"web/apps/" file in
      let ours = if List.exists (fun file -> not (is_page file)) theirs then List.filter (fun file -> List.mem file theirs || not (is_page file)) ours else ours in
      if ours <> theirs || bytes <> [] then begin
        incr different;
        Printf.printf "after %s:\n  wrong here [%s], with dune [%s]\n  other files: %s\n%s\n%!" (String.concat "; " (List.rev !since)) (String.concat " " ours) (String.concat " " theirs) (String.concat " " (List.map fst bytes))
          (if ours <> theirs then said ^ "\n---\n" ^ (match !latest with Some { wrong; _ } -> String.concat "\n" (List.map (fun (w : Fennec_loop.Side.wrong) -> w.said) wrong) | None -> "") else "")
      end
    end;
    since := []
  in
  for n = 1 to steps do
    let step = Steps.next model in
    List.iter (fun (what, file, text) -> since := (what ^ " " ^ file) :: !since; Steps.keep model file text; put dir file text) step;
    (match Fennec_loop.Warm.save warm (List.map (fun (_, file, _) -> file) step) with `Begun -> () | `Unknown -> incr unknown; if fst (build ()) = 0 then (ignore (Fennec_loop.Warm.agrees warm); latest := None));
    work (Random.State.float random 0.06);
    if n mod 8 = 0 || n = steps then compare_all ()
  done;
  Printf.printf "%d steps, compared %d times, %d differ, %d left to dune\n" steps !compared !different !unknown;
  List.iter (fun file -> put dir file (Hashtbl.find_opt model.first file)) (Steps.changed model);
  if !different > 0 then exit 1

(* ---- tests and the server, as copies of a process that has the framework loaded ---- *)

open Fennec_forks

type runs = { parent : Forks.t; runner : Test_run.runner; serving : Serving.t; port : int; dir : string }

let ms_since from = (Unix.gettimeofday () -. from) *. 1000.
let rec until runs what = match what () with Some found -> found | None -> ignore (try Unix.select (Serving.waiting runs.serving) [] [] 0.05 with Unix.Unix_error (EINTR, _, _) -> ([], [], [])); Serving.step runs.serving; until runs what
let good = function Ok it -> it | Error why -> failwith why

let start_runs ~dir ~own warm =
  let program = Fennec_loop.Warm.program warm in
  let folder = own ^ "/programs" in
  let begun = Unix.gettimeofday () in
  let parent = good (Forks.start ~ocamlc:program.ocamlc ~folder ~stubs:program.stubs ~settings:[] program.packages) in
  let runner = Option.get (good (Test_run.runner ~ocamlc:program.ocamlc ~folder ~packages:program.packages)) in
  let runs = { parent; runner; serving = Serving.create parent; port = 4870; dir } in
  until runs (fun () -> match Forks.state parent with Loading -> None | Ready -> Some () | Broken why -> failwith why);
  Printf.printf "%d packages loaded after %.0f ms\n%!" (List.length program.packages) (ms_since begun);
  runs

let test runs warm which =
  match Fennec_loop.Warm.tests warm which with
  | None -> None
  | Some tests ->
    let begun = Unix.gettimeofday () in
    let built = runs.dir ^ "/_build/default" in
    let libraries = List.map (fun (name, folder) -> (name, Filename.concat built folder)) tests.libraries in
    let run = Test_run.start runs.parent runs.runner ~folder:built ~files:((Fennec_loop.Warm.program warm).for_tests @ tests.files) ~only:tests.only ~libraries in
    let result = until runs (fun () -> Test_run.result run) in
    Some (List.length tests.files, result, ms_since begun)

let serve runs warm =
  let settings =
    [ ("FENNEC_ENV", "development"); ("FENNEC_DEV_UI", "1"); ("FENNEC_PORT", string_of_int runs.port); ("FENNEC_WEB_ROOT", runs.dir ^ "/_build/browser/webroot"); ("FENNEC_SECRET", String.make 40 'x'); ("MONGO_URL", ":memory:");
      ("FENNEC_DEV_LIVERELOAD", "0") ]
  in
  Serving.start runs.serving { folder = runs.dir; settings; its_own = []; files = Fennec_loop.Warm.server warm; settled = Fennec_loop.Warm.settled warm };
  let heard = Buffer.create 100 in
  until runs (fun () ->
      if Serving.is_starting runs.serving then None
      else begin
        Buffer.add_string heard (Serving.said runs.serving);
        let has_ended = match Serving.running runs.serving with Some { status = Some _; _ } -> true | _ -> false in
        if Fennec_dev.Diagnostics.find_sub (Buffer.contents heard) "[fennec:urls]" <> None then Some () else if has_ended then failwith (Buffer.contents heard) else None
      end)

let () =
  let areas = ref 4 and apps = ref 2 and rounds = ref 3 and only = ref "" and steps = ref 0 and seed = ref 1 and run = ref false in
  Arg.parse [ ("--areas", Arg.Set_int areas, "N"); ("--apps", Arg.Set_int apps, "N"); ("--rounds", Arg.Set_int rounds, "N"); ("--only", Arg.Set_string only, "WORDS"); ("--steps", Arg.Set_int steps, "N"); ("--seed", Arg.Set_int seed, "N"); ("--run", Arg.Set run, "the tests that a save concerns, and the server") ] (fun word -> raise (Arg.Bad word)) "How fast the compiler answers.";
  let dir = Unix.realpath (Filename.get_temp_dir_name ()) ^ Printf.sprintf "/fennec-scale/%dx%d" !areas !apps in
  let files = Grown.files ~areas:!areas ~apps:!apps in
  Loop.write dir files;
  (* what an earlier run left *)
  List.iter (fun file -> if not (List.mem_assoc file files) then Sys.remove (Filename.concat dir file)) (List.concat_map (fun top -> Loop.files_below ~root:dir top) [ "collections"; "workflows"; "web" ]);
  let dir = Unix.realpath dir in
  let build () = command dir [ "dune"; "build"; "--profile"; "fastdev"; "@./dev" ] in
  let code, said = build () in
  if code <> 0 then failwith said;
  let rules = dir ^ "/_build/describe.noindex" in
  let places = Fennec_loop.Side.{ root = dir; home = ""; dune = dir ^ "/_build"; own = dir ^ "/_build/loop.noindex"; rules; fennec = Sys.getcwd () ^ "/_build/install/default/bin/fennec" } in
  let begun = Unix.gettimeofday () in
  let ask targets =
    let out = Filename.temp_file "fennec" ".txt" in
    ignore (Sys.command (Printf.sprintf "cd %s && DUNE_BUILD_DIR=%s dune rules --profile fastdev %s > %s 2>/dev/null" (Filename.quote dir) rules (String.concat " " (List.map Filename.quote targets)) out));
    Loop.read out
  in
  let warm = Fennec_loop.Warm.create places ~ask in
  Printf.printf "ready after %.0f ms\n%!" ((Unix.gettimeofday () -. begun) *. 1000.);
  let runs = if !run then Some (start_runs ~dir ~own:places.own warm) else None in
  let told_tests = function
    | None -> print_string "\n   no tests"
    | Some (files, (r : Test_run.result), ms) -> Printf.printf "\n   tests: %d passed, %d failed, %d files, %.0f ms" r.passed r.failed files ms; if r.failed > 0 then print_string ("\n" ^ r.said)
  in
  let time what = let begun = Unix.gettimeofday () in what (); ms_since begun in
  Option.iter
    (fun runs ->
      told_tests (test runs warm `All);
      let first = time (fun () -> serve runs warm) in
      let page = time (fun () -> let status, text = Loop.get ~port:runs.port "/" in Printf.printf "\n   / answers %d, %d bytes" status (String.length text)) in
      Printf.printf "\n   the server is up after %.0f ms (%d files), a page after %.0f, and again after %.0f\n%!" first (List.length (Fennec_loop.Warm.server warm)) page (time (fun () -> serve runs warm)))
    runs;
  let number = ref (int_of_float (Unix.time ()) mod 100_000 * 100) in
  let served = Fennec_loop.Warm.served warm in
  (* what browsers get of it *)
  let page () =
    let rec go () = match Fennec_loop.Served.step served with Some answer -> Some answer | None -> if Fennec_loop.Served.is_working served then (ignore (Unix.select (Fennec_loop.Served.waiting served) [] [] 1.); go ()) else None in
    go ()
  in
  let told_page = function
    | None -> ()
    | Some (a : Fennec_loop.Served.answer) ->
      let script (name, again) = match again with Some texts -> Printf.sprintf "%s takes %d modules, %d bytes" name (List.length texts) (List.fold_left (fun n text -> n + String.length text) 0 texts) | None -> name ^ " loads" in
      let few = List.filteri (fun i _ -> i < 2) (List.map script a.scripts) in
      Printf.printf "\n   the page: %.0f ms, %d scripts (%s), %d sheets" a.ms (List.length a.scripts) (String.concat "; " few) (List.length a.sheets);
      List.iter (fun (w : Fennec_loop.Side.wrong) -> Printf.printf "\n   WRONG %s: %s" w.file w.said) a.wrong
  in
  let save file text =
    let path = Filename.concat dir file in
    if text = "" then Sys.remove path else Fennec_dev.Scaffold.write_file path text;
    match Fennec_loop.Warm.save warm [ file ] with
    | `Unknown -> None
    | `Begun when not (Fennec_loop.Warm.is_working warm) -> Some { Fennec_loop.Warm.wrong = []; warned = []; server = []; browser = []; ms = 0. }
    | `Begun ->
      let rec go () =
        match Fennec_loop.Warm.step warm with
        | Some answer -> Some answer
        | None -> ignore (Unix.select (Fennec_loop.Warm.waiting warm) [] [] 1.); go ()
      in
      go ()
  in
  if !steps > 0 then at_random ~dir ~warm ~build ~areas:!areas ~apps:!apps ~seed:!seed !steps
  else
  List.iter
    (fun (kind : Saves.t) ->
      let before = Option.value (List.assoc_opt kind.file files) ~default:"" in
      if (!only = "" || Fennec_dev.Diagnostics.find_sub kind.name !only <> None) then begin
        let round () = incr number; let answer = save kind.file (kind.change !number before) in ignore (page ()); let undone = save kind.file before in ignore (page ()); (answer, undone) in
        let all = List.init !rounds (fun _ -> round ()) in
        let times which = List.filter_map (fun pair -> Option.map (fun (a : Fennec_loop.Warm.answer) -> a.ms) (which pair)) all in
        let last = fst (List.hd (List.rev all)) in
        Printf.printf "%-32s %5.0f ms, undone %3.0f ms" kind.name (median (times fst)) (median (times snd));
        (match last with
         | Some { wrong = []; server; browser; _ } -> Printf.printf ", %d and %d modules" (List.length server) (List.length browser)
         | Some { wrong; _ } -> List.iter (fun (w : Fennec_loop.Side.wrong) -> Printf.printf "\n   %s: %s" w.file (String.concat "\n   " (String.split_on_char '\n' (String.trim w.said)))) wrong
         | None -> print_string "it does not know the file");
        (* and what dune makes of the same *)
        incr number;
        let now = save kind.file (kind.change !number before) in
        told_page (page ());
        (match (runs, now) with
         | Some runs, Some { wrong = []; server; _ } ->
           told_tests (test runs warm (`Concerned_by server));
           Serving.changed runs.serving server;
           let first = time (fun () -> serve runs warm) in
           Printf.printf "\n   the server is up after %.0f ms, with the next change there after %.0f" first (median (List.init 3 (fun _ -> Serving.changed runs.serving server; time (fun () -> serve runs warm))))
         | _ -> ());
        (match now with
         | Some { wrong = []; _ } ->
           ignore (build ());
           let compared = Fennec_loop.Warm.agrees warm in
           Printf.printf ". dune: %d files, %s" (List.length compared) (match List.filter (fun (_, same) -> not same) compared with [] -> "the same" | others -> "OTHERWISE: " ^ String.concat ", " (List.map fst others))
         | _ -> ());
        ignore (save kind.file before);
        ignore (page ());
        Printf.printf "\n%!"
      end)
    (Saves.all ~apps:!apps ~area:(!areas / 2));
  Option.iter (fun runs -> Serving.close runs.serving; Forks.close runs.parent) runs
