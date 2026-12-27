(* same.exe [--areas N] [--apps N] [--steps N] [--seed N] [--in FOLDER] [--fennec PROGRAM]: see README.md *)
open Scale

let contains = Fennec_dev.Dune_watch.find_sub

(* the same files in a second folder, built by dune alone and served by what came out of it *)
module Plain = struct
  type t = { dir : string; port : int; targets : string list; exe : string }
  type outcome = { builds : bool; wrong : string list; failing : string list; printed : string }

  let command t args =
    let out = Filename.concat t.dir ".fennec/plain.txt" in
    Fennec_dev.Scaffold.mkdir_p (Filename.dirname out);
    let line = Filename.quote_command "dune" ~stdout:out ~stderr:out ([ "build"; "--root"; t.dir; "--profile"; "fastdev"; "-j"; "4" ] @ args) in
    let code = Sys.command line in
    (code = 0, Loop.read out)

  (* File "web/components/a.mlx", line 3, characters 1-2: an error is told with it, and so is a warning *)
  let wrong_files printed =
    let lines = String.split_on_char '\n' printed in
    let named line = match String.split_on_char '"' line with "File " :: file :: _ -> Some file | _ -> None in
    let rec go at = function
      | line :: rest when named line <> None -> go (named line) rest
      | line :: rest when String.starts_with ~prefix:"Error" line -> Option.to_list at @ go None rest
      | _ :: rest -> go at rest
      | [] -> []
    in
    List.sort_uniq compare (go None lines)

  (* FAIL  what is tested (0.1ms) (web/components/a.mlx:22) *)
  let failing printed =
    let name line = match String.rindex_opt line '(' with Some i when i > 0 -> (match String.rindex_from_opt line (i - 1) '(' with Some j -> Some (String.trim (String.sub line 4 (j - 4))) | None -> None) | _ -> None in
    List.sort_uniq compare (List.filter_map (fun line -> let line = String.trim line in if String.starts_with ~prefix:"FAIL" line then name line else None) (String.split_on_char '\n' printed))

  let build t =
    let builds, printed = command t t.targets in
    if not builds then { builds; wrong = wrong_files printed; failing = []; printed }
    else
      let _, tested = command t [ "@runtest" ] in
      { builds; wrong = []; failing = failing tested; printed = tested }

  let serving t asked =
    let log = Unix.openfile (Filename.concat t.dir ".fennec/server.txt") [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
    let env = Array.append [| "FENNEC_PORT=" ^ string_of_int t.port; "MONGO_URL=:memory:"; "FENNEC_SECRET=0123456789abcdef0123456789abcdef" |] (Unix.environment ()) in
    let pid = Unix.create_process_env (Filename.concat t.dir t.exe) [| t.exe |] env Unix.stdin log log in
    Unix.close log;
    Fun.protect ~finally:(fun () -> Unix.kill pid Sys.sigkill; ignore (Unix.waitpid [] pid)) @@ fun () ->
    if not (Loop.until ~limit:20. (fun () -> fst (Loop.get ~port:t.port "/app0") = 200)) then failwith ("the plain server does not serve:\n" ^ Loop.read (Filename.concat t.dir ".fennec/server.txt"));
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

let () =
  let areas = ref 4 and apps = ref 2 and steps = ref 30 and seed = ref (int_of_float (Unix.time ()) mod 100_000) and place = ref "" and fennec = ref "fennec" and port = ref 9640 in
  Arg.parse
    [ ("--areas", Arg.Set_int areas, "N areas of twelve modules (4)"); ("--apps", Arg.Set_int apps, "N apps that show them (2)"); ("--steps", Arg.Set_int steps, "N random steps (30)");
      ("--seed", Arg.Set_int seed, "N the same steps again"); ("--in", Arg.Set_string place, "FOLDER for the two copies"); ("--fennec", Arg.Set_string fennec, "PROGRAM (fennec)"); ("--port", Arg.Set_int port, "PORT (9640)") ]
    (fun word -> raise (Arg.Bad word)) "Whether what fennec dev says and serves is what a plain dune build makes of the same files.";
  let place = if !place = "" then Printf.sprintf "%s/fennec-scale/same-%dx%d" (Filename.get_temp_dir_name ()) !areas !apps else !place in
  let looped = Filename.concat place "looped" and plain = Filename.concat place "plain" in
  let areas = !areas and apps = !apps in
  let files = Grown.files ~areas ~apps in
  let first = Hashtbl.of_seq (List.to_seq files) in
  let current = Hashtbl.copy first in
  let folders = [ looped; plain ] in
  (* what an earlier run left *)
  List.iter
    (fun dir ->
      Loop.write dir files;
      List.iter
        (fun file -> if not (Hashtbl.mem first file) then Sys.remove (Filename.concat dir file))
        (List.concat_map (fun top -> Loop.files_below ~root:dir top) [ "collections"; "workflows"; "web" ]))
    folders;
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.catch_break true;
  Random.init !seed;
  Printf.printf "%d files, seed %d, in %s\n%!" (List.length files) !seed place;
  let loop = Loop.start ~fennec:!fennec ~dir:looped ~port:!port () in
  let are_the_same =
    Fun.protect ~finally:(fun () -> Loop.stop loop) @@ fun () ->
  let plain = { Plain.dir = plain; port = !port + 20; targets = [ "@./dev" ]; exe = "_build/default/server.bc" } in
  let any list = List.nth list (Random.int (List.length list)) in
  let number = ref (Random.int 1000 * 1000) in
  let set dir file text = let path = Filename.concat dir file in match text with Some text -> Fennec_dev.Scaffold.write_file path text | None -> if Sys.file_exists path then Sys.remove path in
  (* into the model and into the looped folder; dune's own copy gets the same once it has come to rest *)
  let save file text =
    (match text with Some text -> Hashtbl.replace current file text | None -> Hashtbl.remove current file);
    set looped file text
  in
  let random_save () =
    incr number;
    let save_of = any (Saves.all ~apps ~area:(Random.int areas)) in
    (save_of.name, save_of.file, Some (save_of.change !number (Option.value (Hashtbl.find_opt first save_of.file) ~default:"")))
  in
  let changed () =
    let of_first = Hashtbl.fold (fun file text all -> if Hashtbl.find_opt current file <> Some text then file :: all else all) first [] in
    List.sort compare (Hashtbl.fold (fun file _ all -> if Hashtbl.mem first file then all else file :: all) current of_first)
  in
  let undo file = ("undo", file, Hashtbl.find_opt first file) in
  let step () =
    match (Random.int 100, changed ()) with
    | n, (_ :: _ as files) when n < 30 -> [ undo (any files) ]
    | n, (_ :: _ as files) when n < 36 -> List.map undo files
    | n, _ when n < 46 -> List.init (2 + Random.int 3) (fun _ -> random_save ())
    | n, _ when n < 52 -> [ (let i = Random.int areas in ("delete", Printf.sprintf "web/components/%s/card%d_%d.mlx" (Grown.folder i) i (Random.int 3), None)) ]
    | n, _ when n < 60 ->
      let i = Random.int areas in
      let name = Printf.sprintf "card%d_%d.mlx" i (Random.int 3) in
      let old = Printf.sprintf "web/components/%s/%s" (Grown.folder i) name in
      (match Hashtbl.find_opt current old with Some text -> [ ("moved", old, None); ("to here", "web/components/moved/" ^ name, Some text) ] | None -> [ random_save () ])
    | _ -> [ random_save () ]
  in
  (* a test that fails is told with the save that broke it, and not again with every other *)
  let told_failing = ref [] and wrong = ref 0 and late = ref 0 in
  let compare_all told =
    List.iter
      (fun file -> set plain.dir file (Hashtbl.find_opt current file))
      (List.sort_uniq compare (changed () @ List.map fst files @ List.filter (fun file -> not (Hashtbl.mem current file)) (List.concat_map (fun top -> Loop.files_below ~root:plain.dir top) [ "collections"; "workflows"; "web" ])));
    let truth = Plain.build plain in
    let problems = ref [] in
    let problem fmt = Printf.ksprintf (fun text -> problems := text :: !problems) fmt in
    let builds = told.Loop.kind <> "build_failed" in
    if builds <> truth.builds then problem "it said %s, and dune: %s\n%s" (if builds then "that it builds" else "that it does not build") (if truth.builds then "it does" else "it does not") truth.printed
    else if not builds then begin
      let said = List.sort_uniq compare told.wrong in
      if said <> truth.wrong then problem "it named [%s] as wrong, and dune [%s]:\n%s" (String.concat "; " said) (String.concat "; " truth.wrong) truth.printed
    end
    else begin
      let names = String.concat "; " in
      (match List.filter (fun name -> not (List.mem name truth.failing)) told.failing with [] -> () | more -> problem "it said that these fail, and with dune they do not: %s" (names more));
      told_failing := List.filter (fun name -> List.mem name truth.failing) (told.failing @ !told_failing);
      (match List.filter (fun name -> not (List.mem name !told_failing)) truth.failing with [] -> () | more -> problem "it has not said that these fail: %s" (names more));
      Plain.serving plain (fun () ->
          List.iter
            (fun i ->
              let page = Grown.page ~apps i in
              List.iter
                (fun address ->
                  let ours = shown (Loop.get ~port:!port address) and theirs = shown (Loop.get ~port:plain.port address) in
                  if ours <> theirs then problem "%s is another page (%d, and %d with dune):\n%s\n\n%s" address (fst ours) (fst theirs) (snd ours) (snd theirs))
                [ page; page ^ "/new"; page ^ "/extra" ])
            (List.init areas Fun.id);
          List.iter
            (fun file ->
              let ours = body (Loop.get ~port:!port file) and theirs = body (Loop.get ~port:plain.port file) in
              if ours <> theirs then problem "%s is another file: %d bytes, and %d with dune" file (String.length ours) (String.length theirs))
            (List.concat (List.init apps (fun k -> [ Printf.sprintf "/_apps/app%d/main.js" k; Printf.sprintf "/_apps/app%d/main.css" k ]))))
    end;
    List.rev !problems
  in
  for step_number = 1 to !steps do
    let changes = step () in
    (* now and then the next one is saved while the last one is being worked on *)
    let overlapping = Random.int 100 < 20 in
    let changes = List.filter (fun (_, file, text) -> Hashtbl.find_opt current file <> text) (changes @ if overlapping then [ random_save () ] else []) in
    if changes <> [] then begin
      Printf.printf "%3d %s%!" step_number (String.concat ", " (List.map (fun (what, file, _) -> what ^ " " ^ Filename.basename file) changes));
      let last = List.length changes - 1 in
      let after = ref (Loop.mark loop) in
      List.iteri
        (fun i (_, file, text) ->
          if i = last && overlapping then Unix.sleepf (Random.float 0.4);
          after := Loop.mark loop;
          save file text)
        changes;
      let judged = compare_all (Loop.told loop ~after:!after) in
      (* the build of the first save may have come to its end just after the second *)
      let next () = if List.length changes > 1 then (match Loop.told loop ~limit:5. ~after:(!after + 1) with told -> Some told | exception Failure _ -> None) else None in
      match (judged, if judged = [] then None else next ()) with
      | [], _ -> print_endline ": the same"
      | _, Some told when compare_all told = [] -> incr late; print_endline ": the same, with its second word"
      | problems, _ ->
        incr wrong;
        print_endline ": NOT THE SAME";
        List.iter print_endline problems
    end
  done;
  Printf.printf "%d of %d steps came out otherwise than with dune, and %d were told of too early\n" !wrong !steps !late;
  !wrong = 0
  in
  (* [exit] would leave the loop running *)
  if not are_the_same then exit 1
