external open_ : unit -> Unix.file_descr = "fennec_saves_open"
external add : Unix.file_descr -> string -> bool -> int = "fennec_saves_add"
external forget : Unix.file_descr -> int -> unit = "fennec_saves_forget"
external read : Unix.file_descr -> (int * string) list = "fennec_saves_read"

(* One place that is looked at, by the number of its events. A file has none of its own on Linux. *)
type place = { path : string; is_folder : bool }
type look = float * int * int

type t = {
  root : string;
  is_ours : string -> bool;
  events : Unix.file_descr;
  places : (int, place) Hashtbl.t;
  numbers : (string, int) Hashtbl.t;
  files : (string, look) Hashtbl.t; (* as they were seen last *)
  inside : (string, string list) Hashtbl.t; (* what a folder had in it *)
}

let ready t = t.events
let below folder name = if folder = "" then name else Filename.concat folder name
let absolute t path = if path = "" then t.root else Filename.concat t.root path

let watch t path ~is_folder =
  let number = add t.events (absolute t path) is_folder in
  if number >= 0 then (Hashtbl.replace t.places number { path; is_folder }; Hashtbl.replace t.numbers path number)

let unwatch t path =
  match Hashtbl.find_opt t.numbers path with
  | None -> ()
  | Some number ->
    Hashtbl.remove t.numbers path;
    (* on Linux a folder that has moved keeps its number, and may be known by its new path already *)
    match Hashtbl.find_opt t.places number with
    | Some place when place.path = path -> Hashtbl.remove t.places number; forget t.events number
    | Some _ | None -> ()

let gone t path tell =
  let rec go path =
    unwatch t path;
    if Hashtbl.mem t.files path then (Hashtbl.remove t.files path; tell path);
    match Hashtbl.find_opt t.inside path with
    | Some names -> Hashtbl.remove t.inside path; List.iter (fun name -> go (below path name)) names
    | None -> ()
  in
  go path

(* What is at that place now. It is looked at after it is watched, so nothing falls in between. *)
let rec look t path tell =
  match Unix.lstat (absolute t path) with
  | exception Unix.Unix_error _ -> gone t path tell
  | { st_kind = S_DIR; _ } ->
    if Hashtbl.mem t.files path then gone t path tell;
    if not (Hashtbl.mem t.inside path) then watch t path ~is_folder:true;
    folder t path tell
  | { st_kind = S_REG; st_mtime; st_ino; st_size; _ } ->
    if Hashtbl.mem t.inside path then gone t path tell;
    let now = (st_mtime, st_ino, st_size) in
    (match Hashtbl.find_opt t.files path with
     | Some known when known = now -> ()
     | known ->
       (* another file by the same name *)
       (match known with Some (_, number, _) when number = st_ino -> () | Some _ -> unwatch t path; watch t path ~is_folder:false | None -> watch t path ~is_folder:false);
       Hashtbl.replace t.files path now;
       tell path)
  | _ -> gone t path tell

and folder t path tell =
  let names = match Sys.readdir (absolute t path) with names -> List.filter t.is_ours (Array.to_list names) | exception Sys_error _ -> [] in
  let before = Option.value (Hashtbl.find_opt t.inside path) ~default:[] in
  Hashtbl.replace t.inside path names;
  let now = Hashtbl.create (List.length names) in
  List.iter (fun name -> Hashtbl.replace now name ()) names;
  List.iter (fun name -> if not (Hashtbl.mem now name) then gone t (below path name) tell) before;
  List.iter (fun name -> look t (below path name) tell) names

let start ~root ~is_ours =
  let table () = Hashtbl.create 1024 in
  let t = { root; is_ours; events = open_ (); places = table (); numbers = table (); files = table (); inside = table () } in
  look t "" ignore;
  t

let changed t =
  let told = Hashtbl.create 8 in
  let tell path = Hashtbl.replace told path () in
  (* a file that was written may look as before: the clock of some file systems counts in milliseconds *)
  let written path = if Hashtbl.mem t.files path then tell path; look t path tell in
  let heard (number, name) =
    match Hashtbl.find_opt t.places number with
    | Some { path; is_folder = false } -> written path
    | Some { path; is_folder = true } when name = "" -> look t path tell
    | Some { path; _ } ->
      if t.is_ours name then begin
        let inside = Option.value (Hashtbl.find_opt t.inside path) ~default:[] in
        if not (List.mem name inside) then Hashtbl.replace t.inside path (name :: inside);
        written (below path name)
      end
    (* some were lost *)
    | None -> if number < 0 then look t "" tell
  in
  let rec all () = match read t.events with [] -> () | events -> List.iter heard events; all () in
  all ();
  List.sort compare (List.of_seq (Hashtbl.to_seq_keys told))

let files t = List.of_seq (Hashtbl.to_seq t.files)

let stop t =
  Hashtbl.iter (fun number _ -> forget t.events number) t.places;
  Hashtbl.reset t.places;
  Unix.close t.events

let%fixture in_a_project f =
  let root = Unix.realpath (Filename.temp_dir "fennec-watch" "") in
  let run line = if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote root) line) <> 0 then failwith line in
  run "mkdir -p web/pages _build && echo 1 > web/a.ml && echo 1 > web/pages/b.ml && echo 1 > _build/c.ml";
  let t = start ~root ~is_ours:(fun name -> name.[0] <> '_' && name.[0] <> '.') in
  Fun.protect ~finally:(fun () -> stop t; ignore (Sys.command ("rm -r " ^ Filename.quote root))) (fun () -> f (fun line -> run line; changed t))

let%test_unit "written, made, moved, deleted: told once, and never too late [budget 2s: starts programs]" =
  in_a_project (fun after ->
      let is what line files = Hunt_unit.check_eq what ~expected:files ~got:(after line) in
      is "nothing" "true" [];
      is "written into" "echo 2 > web/a.ml" [ "web/a.ml" ];
      is "nothing more" "true" [];
      is "the same again" "echo 2 > web/a.ml" [ "web/a.ml" ];
      is "another file in its place" "echo 3 > web/.a && mv web/.a web/a.ml" [ "web/a.ml" ];
      is "which is written into" "echo 4 >> web/a.ml" [ "web/a.ml" ];
      is "what is not ours" "echo 5 > _build/c.ml && echo 5 > web/_d.ml" [];
      is "two at once" "echo 6 > web/a.ml && echo 6 > web/pages/b.ml" [ "web/a.ml"; "web/pages/b.ml" ];
      is "a new one" "echo 7 > web/pages/c.ml" [ "web/pages/c.ml" ];
      is "in a new folder" "mkdir -p web/x/y && echo 8 > web/x/y/d.ml" [ "web/x/y/d.ml" ];
      is "and written into" "echo 9 > web/x/y/d.ml" [ "web/x/y/d.ml" ];
      is "a file has moved" "mv web/x/y/d.ml web/e.ml" [ "web/e.ml"; "web/x/y/d.ml" ];
      is "a folder has moved" "mv web/pages web/x/" [ "web/pages/b.ml"; "web/pages/c.ml"; "web/x/pages/b.ml"; "web/x/pages/c.ml" ];
      is "and what is in it is written into" "echo 10 > web/x/pages/b.ml" [ "web/x/pages/b.ml" ];
      is "deleted" "rm web/e.ml" [ "web/e.ml" ];
      is "a whole folder" "rm -r web/x" [ "web/x/pages/b.ml"; "web/x/pages/c.ml" ];
      is "a folder where a file was" "rm web/a.ml && mkdir web/a.ml && echo 11 > web/a.ml/f.ml" [ "web/a.ml"; "web/a.ml/f.ml" ])

let%test "a file that comes and goes before anybody asks is nothing [budget 500ms: starts programs]" = in_a_project (fun after -> after "echo 1 > web/t.tmp && rm web/t.tmp" = [])
