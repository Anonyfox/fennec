open Fennec_layout

(* What a file says and what is in a folder is asked for all of them after every save, and is remembered until it is something else. *)
type t = { home : string; folders : (string, (string, unit) Hashtbl.t) Hashtbl.t; texts : (string, string) Hashtbl.t; says : (string, Says.page) Hashtbl.t; names : (string, string list) Hashtbl.t; in_order : (string, string list) Hashtbl.t; mutable model : (Model.t, string) result option; mutable before : Model.t option; others : (string, unit) Hashtbl.t (* the folders that are others than in it *) }

let home t = t.home
let looked_at = List.filter (fun folder -> not (List.mem folder [ "test"; "vendor"; "private" ])) Place.folders
let is_looked_at file = match String.split_on_char '/' file with top :: _ -> List.mem top looked_at | [] -> false

(* [sed -i], editors and agents write a file beside the one they mean, and give it that one's name then: [sedFtLfAW], [card.mlx~], [card.mlx.tmp.4711] *)
let is_beside file =
  let name = Filename.basename file in
  let is_source ending = List.mem ending [ "ml"; "mli"; "mlx"; "css"; "scss" ] in
  is_looked_at file
  && (not (String.starts_with ~prefix:"public/" file))
  && name <> "dune"
  &&
  match List.rev (String.split_on_char '.' name) with
  | [ _ ] -> true
  | last :: before -> String.ends_with ~suffix:"~" last || ((not (is_source last)) && List.exists (fun part -> is_source part || part = "tmp") before)
  | [] -> false

let%test "what is written beside the file that is meant" =
  List.for_all is_beside [ "web/components/sedFtLfAW"; "web/components/card.mlx.tmp.4711.8f3a"; "web/apps/shop/index.mlx~"; "lib/4913"; "texts/de.tmp.json" ]
  && not (List.exists is_beside [ "web/components/card.mlx"; "web/components/logo.svg"; "texts/de.json"; "lib/money.mli"; "lib/dune"; "public/CNAME"; "server.ml"; "dune-project" ])

(* of a picture, a font or a translation it matters that it is there *)
let is_read file = List.mem (Filename.extension file) [ ".ml"; ".mlx"; ".css"; ".scss" ]
let above path = match Filename.dirname path with "." -> "" | folder -> folder

let rec there t path =
  let folder = above path in
  Hashtbl.remove t.in_order folder;
  let names =
    match Hashtbl.find_opt t.folders folder with
    | Some names -> names
    | None ->
      let names = Hashtbl.create 8 in
      Hashtbl.replace t.folders folder names;
      if folder <> "" then there t folder;
      names
  in
  Hashtbl.replace names (Filename.basename path) ()

(* a folder with nothing in it is none *)
let rec gone t path =
  let folder = above path in
  Hashtbl.remove t.in_order folder;
  match Hashtbl.find_opt t.folders folder with
  | None -> ()
  | Some names ->
    Hashtbl.remove names (Filename.basename path);
    if Hashtbl.length names = 0 && folder <> "" then (Hashtbl.remove t.folders folder; gone t folder)

(* as {!Model.of_tree} calls it *)
let part_of file = match String.split_on_char '/' file with "web" :: "apps" :: app :: _ -> "web/apps/" ^ app | _ -> ""

let put t file text =
  if is_looked_at file then begin
    t.model <- None;
    let is_there = match Hashtbl.find_opt t.folders (above file) with Some names -> Hashtbl.mem names (Filename.basename file) | None -> false in
    if part_of file <> "" || is_there <> (text <> None) then Hashtbl.replace t.others (part_of file) ();
    Hashtbl.remove t.says file;
    Hashtbl.remove t.names file;
    match text with
    | Some text -> there t file; if is_read file then Hashtbl.replace t.texts file text
    | None -> gone t file; Hashtbl.remove t.texts file
  end

let remembered table key find = match Hashtbl.find_opt table key with Some it -> it | None -> let it = find () in Hashtbl.replace table key it; it

let tree t =
  let sorted folder () = List.sort String.compare (List.of_seq (Hashtbl.to_seq_keys (Hashtbl.find t.folders folder))) in
  { App_files.entries = (fun folder -> if Hashtbl.mem t.folders folder then remembered t.in_order folder (sorted folder) else []);
    is_folder = Hashtbl.mem t.folders;
    read = Hashtbl.find_opt t.texts;
    says = (fun file -> remembered t.says file (fun () -> Says.page (Option.value (Hashtbl.find_opt t.texts file) ~default:"")));
    names = (fun file -> remembered t.names file (fun () -> Says.names (Option.value (Hashtbl.find_opt t.texts file) ~default:""))) }

let files t =
  let inside folder names all = Hashtbl.fold (fun name () all -> let path = if folder = "" then name else folder ^ "/" ^ name in if Hashtbl.mem t.folders path then all else path :: all) names all in
  List.sort compare (Hashtbl.fold inside t.folders [])

let model t =
  let made = match t.model with Some made -> made | None -> (match Model.of_tree ?before:(Option.map (fun before -> (before, fun folder -> not (Hashtbl.mem t.others folder))) t.before) (tree t) with model -> Ok model | exception Failure why -> Error why) in
  t.model <- Some made;
  t.before <- Result.to_option made;
  Hashtbl.reset t.others;
  match made with Ok model -> model | Error why -> failwith why

let create ~root ~home =
  let folder = if home = "" then root else Filename.concat root home in
  let disk = App_files.on_disk folder in
  let t = { home; folders = Hashtbl.create 64; texts = Hashtbl.create 256; says = Hashtbl.create 256; names = Hashtbl.create 256; in_order = Hashtbl.create 64; model = None; before = None; others = Hashtbl.create 8 } in
  let rec below path =
    let one name =
      let path = path ^ "/" ^ name in
      if name.[0] = '.' then () else if disk.is_folder path then below path else put t path (if is_read name then disk.read path else Some "")
    in
    List.iter one (disk.entries path)
  in
  List.iter below looked_at;
  t

let%test "it is as the disk after every save: what comes, says something else and goes [budget 500ms: starts programs]" =
  let layout = ("web/apps/shop/layout.mlx", "let base = \"/s\"") in
  Hunt_unit.with_files [ ("a/" ^ fst layout, snd layout); ("a/web/apps/shop/index.mlx", ""); ("a/collections/order.ml", ""); ("a/public/.DS_Store", "") ] @@ fun root ->
  let t = create ~root ~home:"a" in
  let save file text =
    let path = Filename.concat (Filename.concat root "a") file in
    (match text with
     | Some text -> Fur_tools.Files.write (ignore (Sys.command ("mkdir -p " ^ Filename.quote (Filename.dirname path))); path) text
     | None -> Sys.remove path);
    put t file text
  in
  let is_same () = model t = Model.read (Filename.concat root "a") in
  let after file text = save file text; is_same () in
  is_same () && after "web/apps/shop/docs/new.mlx" (Some "let load () = ()") && after "web/apps/shop/layout.mlx" (Some "let base = \"/t\"") && after "lib/money.ml" (Some "")
  && after "public/favicon.svg" (Some "<svg/>") && after "web/apps/press/layout.mlx" (Some "") && after "web/apps/shop/index.mlx" (Some "type t = int\nlet load () = 1") && after "web/apps/shop/docs/new.mlx" None && after "lib/money.ml" None
