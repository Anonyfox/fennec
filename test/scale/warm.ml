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
    let until = Unix.gettimeofday () +. limit in
    let rec go () =
      (match Fennec_loop.Warm.step warm with Some answer -> latest := Some answer | None -> ());
      let left = until -. Unix.gettimeofday () in
      if left > 0. && Fennec_loop.Warm.is_working warm then (ignore (Unix.select (Fennec_loop.Warm.waiting warm) [] [] left); go ())
    in
    go ()
  in
  let compare_all () =
    work 60.;
    (* what it does not know it does not speak of *)
    if not (Fennec_loop.Warm.is_behind warm) then begin
    if Fennec_loop.Warm.is_working warm then failwith "it does not come to an end";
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
    let step = List.filter (fun (_, file, _) -> Filename.extension file <> ".css") (Steps.next model) in
    List.iter (fun (what, file, text) -> since := (what ^ " " ^ file) :: !since; Steps.keep model file text; put dir file text) step;
    (match Fennec_loop.Warm.save warm (List.map (fun (_, file, _) -> file) step) with `Begun -> () | `Unknown -> incr unknown; if fst (build ()) = 0 then (ignore (Fennec_loop.Warm.agrees warm); latest := None));
    work (Random.State.float random 0.06);
    if n mod 8 = 0 || n = steps then compare_all ()
  done;
  Printf.printf "%d steps, compared %d times, %d differ, %d left to dune\n" steps !compared !different !unknown;
  List.iter (fun file -> put dir file (Hashtbl.find_opt model.first file)) (Steps.changed model);
  if !different > 0 then exit 1

let () =
  let areas = ref 4 and apps = ref 2 and rounds = ref 3 and only = ref "" and steps = ref 0 and seed = ref 1 in
  Arg.parse [ ("--areas", Arg.Set_int areas, "N"); ("--apps", Arg.Set_int apps, "N"); ("--rounds", Arg.Set_int rounds, "N"); ("--only", Arg.Set_string only, "WORDS"); ("--steps", Arg.Set_int steps, "N"); ("--seed", Arg.Set_int seed, "N") ] (fun word -> raise (Arg.Bad word)) "How fast the compiler answers.";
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
  let number = ref (int_of_float (Unix.time ()) mod 100_000 * 100) in
  let save file text =
    let path = Filename.concat dir file in
    if text = "" then Sys.remove path else Fennec_dev.Scaffold.write_file path text;
    match Fennec_loop.Warm.save warm [ file ] with
    | `Unknown -> None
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
      if Filename.extension kind.file <> ".css" && (!only = "" || Fennec_dev.Dune_watch.find_sub kind.name !only <> None) then begin
        let round () = incr number; let answer = save kind.file (kind.change !number before) in (answer, save kind.file before) in
        let all = List.init !rounds (fun _ -> round ()) in
        let times which = List.filter_map (fun pair -> Option.map (fun (a : Fennec_loop.Warm.answer) -> a.ms) (which pair)) all in
        let last = fst (List.hd (List.rev all)) in
        if Sys.getenv_opt "KEEP" <> None then Option.iter (fun (a : Fennec_loop.Warm.answer) -> print_endline (String.concat " " (List.map Filename.basename a.server))) last;
        Printf.printf "%-32s %5.0f ms, undone %3.0f ms" kind.name (median (times fst)) (median (times snd));
        (match last with
         | Some { wrong = []; server; browser; _ } -> Printf.printf ", %d and %d modules" (List.length server) (List.length browser)
         | Some { wrong; _ } -> List.iter (fun (w : Fennec_loop.Side.wrong) -> Printf.printf "\n   %s: %s" w.file (String.concat "\n   " (String.split_on_char '\n' (String.trim w.said)))) wrong
         | None -> print_string "it does not know the file");
        (* and what dune makes of the same *)
        incr number;
        (match save kind.file (kind.change !number before) with
         | Some { wrong = []; _ } ->
           ignore (build ());
           if Sys.getenv_opt "KEEP" <> None then ignore (Sys.command (Printf.sprintf "rm -rf %s/was; mkdir -p %s/was; cp -R %s/_build/loop.noindex/default/web/apps/.pages.objs %s/_build/loop.noindex/default/.server.eobjs %s/was/; cp %s/_build/loop.noindex/default/web/apps/*.ml-gen %s/was/" dir dir dir dir dir dir dir));
           let compared = Fennec_loop.Warm.agrees warm in
           Printf.printf ". dune: %d files, %s" (List.length compared) (match List.filter (fun (_, same) -> not same) compared with [] -> "the same" | others -> "OTHERWISE: " ^ String.concat ", " (List.map fst others))
         | _ -> ());
        ignore (save kind.file before);
        Printf.printf "\n%!"
      end)
    (Saves.all ~apps:!apps ~area:(!areas / 2))
