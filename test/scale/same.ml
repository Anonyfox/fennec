(* same.exe [--areas N] [--apps N] [--steps N] [--seed N] [--fresh N] [--update N] [--in FOLDER] [--fennec PROGRAM]: see README.md *)
open Scale

let contains = Fennec_dev.Diagnostics.find_sub

(* An app is the project itself, or lies in a folder of it. Its files are called here as it calls them. *)
let of_project = [ "dune-project"; "dune-workspace" ]
let at ~below file = if List.mem file of_project then file else Filename.concat below file
let in_app ~below file = let n = String.length below + 1 in if below <> "" && String.starts_with ~prefix:(below ^ "/") file then String.sub file n (String.length file - n) else file

(* the same files in a second folder, built by dune alone and served by what came out of it *)
module Plain = struct
  type t = { dir : string; below : string; port : int }
  type outcome = { builds : bool; wrong : string list; failing : string list; printed : string }

  let command t args =
    let out = Filename.concat t.dir ".fennec/plain.txt" in
    Fennec_dev.Scaffold.mkdir_p (Filename.dirname out);
    let line = Filename.quote_command "dune" ~stdout:out ~stderr:out ([ "build"; "--root"; t.dir; "--profile"; "fastdev"; "-j"; "4" ] @ args) in
    let code = Sys.command line in
    (code = 0, Loop.read out)

  (* FAIL  what is tested (0.1ms) (web/components/a.mlx:22) *)
  let failing printed =
    let name line = match String.rindex_opt line '(' with Some i when i > 0 -> (match String.rindex_from_opt line (i - 1) '(' with Some j -> Some (String.trim (String.sub line 4 (j - 4))) | None -> None) | _ -> None in
    List.sort_uniq compare (List.filter_map (fun line -> let line = String.trim line in if String.starts_with ~prefix:"FAIL" line then name line else None) (String.split_on_char '\n' printed))

  let build t =
    let builds, printed = command t [ "@" ^ Filename.concat (if t.below = "" then "." else t.below) "dev" ] in
    if not builds then { builds; wrong = List.map (in_app ~below:t.below) (Steps.wrong_files printed); failing = []; printed }
    else
      let _, tested = command t [ "@" ^ Filename.concat (if t.below = "" then "." else t.below) "runtest" ] in
      { builds; wrong = []; failing = failing tested; printed = tested }

  let serving t asked =
    let log = Unix.openfile (Filename.concat t.dir ".fennec/server.txt") [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
    let env = Array.append [| "FENNEC_PORT=" ^ string_of_int t.port; "MONGO_URL=:memory:"; "FENNEC_SECRET=0123456789abcdef0123456789abcdef" |] (Unix.environment ()) in
    let pid = Unix.create_process_env (List.fold_left Filename.concat t.dir [ "_build/default"; t.below; "server.bc" ]) [| "server.bc" |] env Unix.stdin log log in
    Unix.close log;
    Fun.protect ~finally:(fun () -> Unix.kill pid Sys.sigkill; ignore (Unix.waitpid [] pid)) @@ fun () ->
    if not (Loop.until ~limit:60. (fun () -> fst (Loop.get ~port:t.port "/app0") = 200)) then failwith ("the plain server does not serve:\n" ^ Loop.read (Filename.concat t.dir ".fennec/server.txt"));
    asked ()
end

(* what a page shows. Around it are the port, the token of the visit and what [fennec dev] adds to reload it *)
let shown (status, page) =
  let from = Option.value (contains page "<main") ~default:0 in
  let rest = String.sub page from (String.length page - from) in
  let until = Option.value (contains rest "</main>") ~default:(String.length rest) in
  let without_token text =
    match contains text "name=\"_csrf_token\"" with
    | None -> text
    | Some i -> let j = Option.fold ~none:(String.length text) ~some:(( + ) i) (contains (String.sub text i (String.length text - i)) ">") in String.sub text 0 i ^ String.sub text j (String.length text - j)
  in
  (status, without_token (String.sub rest 0 until))

let body (_, answer) = match contains answer "\r\n\r\n" with Some i -> String.sub answer (i + 4) (String.length answer - i - 4) | None -> answer

(* where two texts part, with what stands there *)
let parting a b =
  let n = min (String.length a) (String.length b) in
  let rec go i = if i < n && a.[i] = b.[i] then go (i + 1) else i in
  let at = go 0 in
  let around text = let from = max 0 (at - 60) in String.escaped (String.sub text from (min 140 (String.length text - from))) in
  Printf.sprintf "from byte %d on:\n  %s\n  %s" at (around a) (around b)

let () =
  let areas = ref 4 and apps = ref 2 and steps = ref 30 and seed = ref (int_of_float (Unix.time ()) mod 100_000) and place = ref "" and fennec = ref "fennec" and port = ref 9640 and below = ref None and fresh = ref 5 and update = ref 5 in
  Arg.parse
    [ ("--areas", Arg.Set_int areas, "N areas of twelve modules (4)"); ("--apps", Arg.Set_int apps, "N apps that show them (2)"); ("--steps", Arg.Set_int steps, "N random steps (30)");
      ("--seed", Arg.Set_int seed, "N the same steps again"); ("--fresh", Arg.Set_int fresh, "N of a hundred steps begin with nothing built (5)"); ("--update", Arg.Set_int update, "N of a hundred find a package updated (5)"); ("--in", Arg.Set_string place, "FOLDER for the two copies"); ("--fennec", Arg.Set_string fennec, "PROGRAM (fennec)"); ("--port", Arg.Set_int port, "PORT (9640)");
      ("--below", Arg.String (fun folder -> below := Some folder), "FOLDER of the project in which the app lies (apps/one with an odd seed)") ]
    (fun word -> raise (Arg.Bad word)) "Whether what fennec dev says and serves is what a plain dune build makes of the same files.";
  let below = match !below with Some folder -> folder | None -> if !seed land 1 = 1 then "apps/one" else "" in
  let place = if !place = "" then Printf.sprintf "%s/fennec-scale/same-%dx%d%s" (Filename.get_temp_dir_name ()) !areas !apps (if below = "" then "" else "-below") else !place in
  let looped = Filename.concat place "looped" and plain = Filename.concat place "plain" in
  let areas = !areas and apps = !apps in
  let files = Grown.files ~areas ~apps in
  let model = Steps.start ~areas ~apps ~seed:!seed in
  let { Steps.first; current; _ } = model in
  let folders = [ looped; plain ] in
  let package = Package.start ~folder:(Filename.concat place "installed") and of_package = Package.files ~below in
  (* what an earlier run left *)
  List.iter
    (fun dir ->
      Loop.write dir (of_package @ List.filter (fun (file, _) -> not (List.mem_assoc file of_package)) (List.map (fun (file, text) -> (at ~below file, text)) files));
      let dir = Filename.concat dir below in
      List.iter
        (fun file -> if not (Hashtbl.mem first file || List.mem_assoc (at ~below file) of_package) then Sys.remove (Filename.concat dir file))
        (List.concat_map (fun top -> Loop.files_below ~root:dir top) [ "collections"; "workflows"; "web" ]))
    folders;
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.catch_break true;
  Printf.printf "%d files, seed %d, in %s\n%!" (List.length files) !seed place;
  let start = Loop.start ~fennec:!fennec ~dir:(Filename.concat looped below) ~port:!port in
  let loop = ref (start ()) in
  let are_the_same =
    Fun.protect ~finally:(fun () -> Loop.stop !loop) @@ fun () ->
  let plain = { Plain.dir = plain; below; port = !port + 20 } in
  let set dir file text = if not (List.mem_assoc (at ~below file) of_package) then let path = Filename.concat dir (at ~below file) in match text with Some text -> Fennec_dev.Scaffold.write_file path text | None -> if Sys.file_exists path then Sys.remove path in
  (* into the model and into the looped folder; dune's own copy gets the same once it has come to rest *)
  let save file text =
    Steps.keep model file text;
    set looped file text
  in
  (* a test that fails is told with the save that broke it, and not again with every other *)
  let told_failing = ref [] and is_untested = ref false and starts = ref 0 and went_on = ref 0 and wrong = ref 0 and late = ref 0 and fresh_starts = ref 0 and updates = ref 0 in
  let compare_all told =
    List.iter
      (fun file -> set plain.dir file (Hashtbl.find_opt current file))
      (List.sort_uniq compare (Steps.changed model @ List.map fst files @ List.filter (fun file -> not (Hashtbl.mem current file)) (List.concat_map (fun top -> Loop.files_below ~root:(Filename.concat plain.dir below) top) [ "collections"; "workflows"; "web" ])));
    let truth = Plain.build plain in
    let problems = ref [] in
    let problem fmt = Printf.ksprintf (fun text -> problems := text :: !problems) fmt in
    let builds = told.Loop.kind <> "build_failed" in
    if builds <> truth.builds then problem "it said %s, and dune: %s\n%s" (if builds then "that it builds" else "that it does not build") (if truth.builds then "it does" else "it does not") truth.printed
    else if not builds then begin
      let said = List.sort_uniq compare (List.map (in_app ~below) told.wrong) in
      (* dune compiles no page as long as a component is wrong, and fennec does as soon as all that the page itself names is known: so it can know of more. That is a file
         which needs one that is wrong or gone *)
      let needs_a_wrong_one file =
        let is_named_in text name = contains text (String.capitalize_ascii (Filename.remove_extension (Filename.basename name))) <> None in
        let gone = List.filter (fun file -> not (Hashtbl.mem current file)) (Steps.changed model @ List.map fst files) in
        let rec go seen = function
          | [] -> false
          | file :: rest when List.mem file seen -> go seen rest
          | file :: rest ->
            let text = Option.value (Hashtbl.find_opt current file) ~default:"" in
            List.exists (is_named_in text) (truth.wrong @ gone) || go (file :: seen) (Hashtbl.fold (fun other _ all -> if is_named_in text other then other :: all else all) current [] @ rest)
        in
        go [] [ file ]
      in
      let is_known file = List.mem file truth.wrong || needs_a_wrong_one file || Steps.is_beyond_dune model ~dune:truth.wrong file in
      if not (List.for_all is_known said && List.for_all (fun file -> List.mem file said) truth.wrong) then problem "it named [%s] as wrong, and dune [%s]:\n%s" (String.concat "; " said) (String.concat "; " truth.wrong) truth.printed
    end
    else begin
      let names = String.concat "; " in
      if !is_untested then (is_untested := false; told_failing := truth.failing);
      (match List.filter (fun name -> not (List.mem name truth.failing)) told.failing with [] -> () | more -> problem "it said that these fail, and with dune they do not: %s" (names more));
      told_failing := List.filter (fun name -> List.mem name truth.failing) (told.failing @ !told_failing);
      (match List.filter (fun name -> not (List.mem name !told_failing)) truth.failing with [] -> () | more -> problem "it has not said that these fail: %s" (names more));
      Plain.serving plain (fun () ->
          List.iter
            (fun addresses ->
              List.iter
                (fun address ->
                  let ours = shown (Loop.get ~port:!port address) and theirs = shown (Loop.get ~port:plain.port address) in
                  if ours <> theirs then problem "%s is another page (%d, and %d with dune):\n%s\n\n%s" address (fst ours) (fst theirs) (snd ours) (snd theirs))
                addresses)
            ([ "/app0/dials" ] :: List.init areas (fun i -> let page = Grown.page ~apps i in [ page; page ^ "/new"; page ^ "/extra"; Package.page ]));
          List.iter
            (fun file ->
              let ours = body (Loop.get ~port:!port file) and theirs = body (Loop.get ~port:plain.port file) in
              if not (ours = theirs || (Filename.basename file = "main.js" && Fennec_loop.Served.is_same_script ours theirs)) then problem "%s is another file: %d bytes, and %d with dune, %s" file (String.length ours) (String.length theirs) (parting ours theirs))
            ("/_apps/fur_islands/main.js" :: List.concat (List.init apps (fun k -> [ Printf.sprintf "/_apps/app%d/main.js" k; Printf.sprintf "/_apps/app%d/main.css" k ]))))
    end;
    List.rev !problems
  in
  (* a page that is open is not asked for again: what it draws itself reaches it in another way than the pages below *)
  let is_taken_over =
    let save_text = List.find (fun (one : Saves.t) -> one.name = "component, text") (Saves.all ~apps ~area:0) in
    let was = Hashtbl.find current save_text.file in
    let told text =
      let after = Loop.mark !loop in
      save save_text.file (Some text);
      let told = Loop.told !loop ~about:save_text.file ~after in
      let is_so = contains told.summary "taken over by the open pages" <> None in
      if not is_so then Printf.printf "a new text in a component did not reach the open pages: %s\n%!" told.summary;
      is_so
    in
    (* one that has just been made for the first time has pages before it has their scripts, and those are loaded again *)
    let is_there script = fst (Loop.get ~port:!port ("/_apps/" ^ script ^ "/main.js")) = 200 in
    if not (Loop.until (fun () -> List.for_all is_there ("fur_islands" :: List.init apps (Printf.sprintf "app%d")))) then failwith "the pages have no scripts";
    List.for_all told [ save_text.change 1 was; was ]
  in
  (* nobody looks, and all of it is there when somebody does again. Now and then dune has not come to an end before *)
  let while_away changes ~is_fresh ~is_updated =
    (* what is wrong is dune's to say at a start, so all is repaired before most of them *)
    if (not is_fresh) && Random.int 100 < 70 then begin
      List.iter (fun file -> save file (Hashtbl.find_opt first file)) (Steps.changed model);
      told_failing := [];
      Unix.sleepf 15.
    end;
    Loop.stop !loop;
    (* as after a clone: the files are there, and nothing of what was made of them *)
    if is_fresh then (incr fresh_starts; ignore (Sys.command (Filename.quote_command "rm" [ "-r"; Filename.concat looped "_build" ])));
    if is_updated then Package.update package;
    List.iter (fun (_, file, text) -> save file text) changes;
    loop := start ~is_right:false ();
  in
  (* it begins again by itself, with what is there now *)
  let while_it_runs changes =
    let before = Loop.mark !loop in
    Package.update package;
    List.iter (fun (_, file, text) -> save file text) changes;
    Loop.begun_again !loop ~after:before
  in
  let told_of ?(on_its_own = ignore) changes ~after ~limit =
    let _, last_file, _ = List.nth changes (List.length changes - 1) in
    match Loop.told !loop ~limit ~about:last_file ~after with
    | told -> on_its_own (); told
    | exception (Failure _ as why) ->
      (* What it begins with is no save, and no test runs for it. That it serves for the first time is then what it has to say *)
      let told = try Loop.told !loop ~limit:100. ~after with Failure _ -> raise why in
      is_untested := told.kind = "ready";
      told
  in
  for step_number = 1 to !steps do
    let changes = Steps.next model in
    (* now and then the next one is saved while the last one is being worked on *)
    let overlapping = Random.int 100 < 20 in
    let changes = List.filter (fun (_, file, text) -> Hashtbl.find_opt current file <> text) (changes @ if overlapping then [ Steps.save model ] else []) in
    if changes <> [] then begin
      Printf.printf "%3d %s%!" step_number (String.concat ", " (List.map (fun (what, file, _) -> what ^ " " ^ Filename.basename file) changes));
      let last = List.length changes - 1 in
      let is_fresh = Random.int 100 < !fresh in
      let is_updated = Random.int 100 < !update in
      let is_away = is_fresh || Random.int 100 < if is_updated then 50 else 25 in
      if is_updated then (incr updates; print_string ", a package updated");
      if is_away then print_string (if is_fresh then ", and nothing is built" else ", while nobody looked");
      let after = ref (Loop.mark !loop) in
      if not (is_away || is_updated) then List.iteri
        (fun i (_, file, text) ->
          if i = last && overlapping then Unix.sleepf (Random.float 0.4);
          after := Loop.mark !loop;
          save file text)
        changes;
      let judged = compare_all (if is_away then (while_away changes ~is_fresh ~is_updated; incr starts; told_of changes ~after:0 ~limit:10. ~on_its_own:(fun () -> incr went_on)) else if is_updated then (let after = while_it_runs changes in told_of changes ~after ~limit:10.) else told_of changes ~after:!after ~limit:20.) in
      (* the build of the first save may have come to its end just after the second *)
      let next () = if List.length changes > 1 && not (is_away || is_updated) then (match Loop.told !loop ~limit:5. ~after:(!after + 1) with told -> Some told | exception Failure _ -> None) else None in
      match (judged, if judged = [] then None else next ()) with
      | [], _ -> print_endline ": the same"
      | problems, Some told when compare_all told = [] -> incr late; print_endline ": the same, with its second word. The first:"; List.iter print_endline problems
      | problems, _ ->
        incr wrong;
        print_endline ": NOT THE SAME";
        List.iter print_endline problems
    end
  done;
  Printf.printf "%d starts, %d of them without waiting for dune, and %d with nothing built. %d updates\n" !starts !went_on !fresh_starts !updates;
  Printf.printf "%d of %d steps came out otherwise than with dune, and %d were told of too early\n" !wrong !steps !late;
  !wrong = 0 && is_taken_over
  in
  (* [exit] would leave the loop running *)
  if not are_the_same then exit 1
