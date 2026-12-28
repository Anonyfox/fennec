(* measure.exe [--areas N] [--apps N] [--rounds N] [--in FOLDER] [--fennec PROGRAM] [--only WORDS] [--update]: see README.md *)
open Scale

let median times = match List.sort compare times with [] -> nan | sorted -> List.nth sorted (List.length sorted / 2)
let ms since = (Unix.gettimeofday () -. since) *. 1000.

(* until dune has built what is there, which it does behind a start: it is written down then *)
let rest ~dir ~since =
  Unix.putenv "FENNEC_DEV_PROFILE" (Fennec_dev.Build_dir.dev_loop_profile ~debug:false);
  let is_written () = Unix.sleepf 1.; match Unix.stat (Fennec_dev.Build_dir.in_build_root ~root:dir ".fennec-left-off") with { st_mtime; _ } -> st_mtime > since | exception Unix.Unix_error _ -> false in
  if not (Loop.until ~limit:1800. is_written) then failwith "dune has not come to an end"

(* With dune at rest in between, for somebody who updates has worked with the app before *)
let after_an_update ~fennec ~dir ~port files =
  let package = Package.start ~folder:(Filename.concat dir "installed") and its = Package.files ~below:"" in
  Loop.write dir (its @ List.filter (fun (file, _) -> not (List.mem_assoc file its)) files);
  let start = Loop.start ~fennec ~dir ~port in
  let is_there () = let _, page = Loop.get ~port Package.page in Fennec_dev.Diagnostics.find_sub page (Printf.sprintf "<p>%d" (Package.number package)) <> None in
  let timed what act =
    let begun = Unix.gettimeofday () in
    let result = act () in
    if not (Loop.until ~limit:600. is_there) then failwith (what ^ ": it is not in the page");
    Printf.printf "%-52s %6.1f s\n%!" what (ms begun /. 1000.);
    result
  in
  let rest () = rest ~dir ~since:(Unix.gettimeofday ()) in
  let loop = ref (timed "it serves" start) in
  Fun.protect ~finally:(fun () -> Loop.stop !loop) @@ fun () ->
  rest ();
  timed "another version of a package, while it runs" (fun () -> Package.update package);
  rest ();
  Loop.stop !loop;
  Package.update package;
  loop := timed "another version of a package, while nobody looked" start

let () =
  let areas = ref 100 and apps = ref 10 and rounds = ref 5 and place = ref "" and fennec = ref "fennec" and only = ref "" and port = ref 9610 and update = ref false in
  Arg.parse
    [ ("--areas", Arg.Set_int areas, "N areas of twelve modules (100)"); ("--apps", Arg.Set_int apps, "N apps that show them (10)"); ("--rounds", Arg.Set_int rounds, "N saves of each kind (5)");
      ("--in", Arg.Set_string place, "FOLDER where the app is written and stays"); ("--fennec", Arg.Set_string fennec, "PROGRAM (fennec)"); ("--only", Arg.Set_string only, "WORDS only the saves whose name has them");
      ("--port", Arg.Set_int port, "PORT (9610)"); ("--update", Arg.Set update, "how long it takes until the app stands on another version of a package, instead of the saves") ]
    (fun word -> raise (Arg.Bad word)) "How long until a save is told, and until it is seen.";
  let dir = if !place = "" then Printf.sprintf "%s/fennec-scale/%dx%d" (Filename.get_temp_dir_name ()) !areas !apps else !place in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.catch_break true;
  let files = Grown.files ~areas:!areas ~apps:!apps in
  if !update then begin
    after_an_update ~fennec:!fennec ~dir:(dir ^ "-updated") ~port:!port files;
    exit 0
  end;
  Loop.write dir files;
  Printf.printf "%d files in %s\n%!" (List.length files) dir;
  let begun = Unix.gettimeofday () in
  let loop = Loop.start ~fennec:!fennec ~dir ~port:!port () in
  Fun.protect ~finally:(fun () -> Loop.stop loop; Loop.write dir files) @@ fun () ->
  let serves = ms begun /. 1000. in
  rest ~dir ~since:begun;
  Printf.printf "it serves after %.1f s\n\n%-32s %7s %9s %9s %9s %9s\n%!" serves "save, median in ms" "budget" "told" "longest" "dune" "seen";
  let named save = !only = "" || Fennec_dev.Scaffold.subst ~find:!only ~repl:"" save.Saves.name <> save.name in
  let number = ref (int_of_float (Unix.time ()) mod 100_000 * 100) in
  let missed = ref 0 in
  (* whoever works on an app goes from file to file, so each round is about other ones *)
  let rounds_of_saves = List.init !rounds (fun i -> Array.of_list (Saves.all ~apps:!apps ~area:(((!areas / 2) + i) mod !areas))) in
  let round (save : Saves.t) =
    let path = Filename.concat dir save.file in
    let before = Option.value (List.assoc_opt save.file files) ~default:"" in
    incr number;
    let after = Loop.mark loop in
    let text = save.change !number before in
    let saved = Unix.gettimeofday () in
    Fennec_dev.Scaffold.write_file path text;
    let told = Loop.told loop ~after in
    let told_ms = ms saved in
    let right = match save.outcome with Fine -> told.kind <> "build_failed" && told.failed = 0 | Wrong_types -> told.kind = "build_failed" | Failed_test -> told.failed > 0 in
    if not right then failwith (Printf.sprintf "%s: it was told\n%s" save.name told.summary);
    let seen_ms =
      Option.map
        (fun (address, words) ->
          let there () = let _, page = Loop.get ~port:!port address in Fennec_dev.Scaffold.subst ~find:(words !number) ~repl:"" page <> page in
          if Loop.until ~limit:30. there then ms saved else failwith (save.name ^ ": it is not in the page"))
        save.shown
    in
    Unix.sleepf 0.7;
    let after = Loop.mark loop in
    if before = "" then Sys.remove path else Fennec_dev.Scaffold.write_file path before;
    ignore (Loop.told loop ~after);
    Unix.sleepf 0.7;
    (told_ms, seen_ms, Option.fold ~none:nan ~some:float told.build_ms)
  in
  Array.iteri
    (fun i (save : Saves.t) ->
      if named save then begin
        let all = List.map (fun saves -> round saves.(i)) rounds_of_saves in
        let told = List.map (fun (t, _, _) -> t) all and seen = List.filter_map (fun (_, s, _) -> s) all in
        if median told > float save.budget_ms then incr missed;
        Printf.printf "%-32s %7d %9.0f %9.0f %9.0f %9s\n%!" save.name save.budget_ms (median told) (List.fold_left max 0. told) (median (List.map (fun (_, _, d) -> d) all))
          (if seen = [] then "" else Printf.sprintf "%.0f" (median seen))
      end)
    (List.hd rounds_of_saves);
  Printf.printf "\n%d over their budget\n" !missed
