type places = { root : string; home : string; dune : string; own : string; rules : string; fennec : string }

type recipes = { recipe : Recipe.t; folders : string list }
type change = string * string option

type task = Work.job
type pool = (string * task) Pool.t
(* What the commands of two files have in common: the library, the extension, and whether the module has an interface. *)
type kind = string * string * bool
type step = { words : string list; output : string option }

type t = {
  places : places;
  picture : Picture.t;
  context : string;
  pool : pool;
  libraries : string list; (* those that this side has, by their folders of compiled modules *)
  modules : Modules.t;
  work : Work.t;
  settings : (string * string) list; (* of whatever runs *)
  ocamldep : string Lazy.t;
  recipes : (kind, recipes) Hashtbl.t;
  steps : (int, step list) Hashtbl.t; (* what is left of a job that runs, by its turn *)
  keys : (int, string) Hashtbl.t; (* what a job's outcome is kept by *)
  kept : (string, string * string) Hashtbl.t; (* outcomes by their keys: the interface and the code *)
  kept_since : string Queue.t;
  prepared : (string, unit) Hashtbl.t; (* what the compiler is given, where it is not dune's of today *)
  stale : (string, unit) Hashtbl.t; (* sources that say something else than what the compiler would be given *)
  named : (string, unit) Hashtbl.t; (* those that ocamldep was asked about here: of the others it is known since dune has made them *)
  names : Names.t;
  interfaces : (Modules.id, string) Hashtbl.t; (* what the interface that is there was compiled from, and with *)
  making : (string, unit) Hashtbl.t; (* makers that have to run, by their mode *)
  not_made : (string, string) Hashtbl.t; (* what is wrong, by the mode of the maker *)
  touched : (string, unit) Hashtbl.t; (* compiled files that are, or were, others than dune had when it was asked last *)
  signatures : (Modules.id, string) Hashtbl.t; (* of those compiled here, as the others were compiled with them *)
  mutable made : Modules.id list;
  took : (Modules.id, float) Hashtbl.t; (* seconds that a compiler needed for it last *)
  interfaces_begun : (int, string) Hashtbl.t; (* the same of a job that runs, by its turn *)
  began : (int, float) Hashtbl.t; (* when a job's compiler was started, by its turn *)
  unwritten : (Modules.id, string * string) Hashtbl.t; (* interfaces as they will be, with what they look like: whoever is about to be read is written first *)
  near : (Modules.id, (string, string) Hashtbl.t) Hashtbl.t; (* what lies in the folder that its compiler looks into: where each link goes *)
  apart : (Modules.id, unit) Hashtbl.t; (* those whose code is still where it was made *)
  seen : (string, float * int) Hashtbl.t; (* dune's files as they were looked at last *)
  mutable is_renamed : bool;
  looks : (string, (float * int) * string) Hashtbl.t; (* from outside, by the file and when that was so *)
  accepted : (string, string) Hashtbl.t; (* what was said of files that are fine, by the file *)
}

type wrong = { file : string; said : string }

let ( / ) = Filename.concat
let read file = In_channel.with_open_bin file In_channel.input_all
let there t path = t.places.own / t.context / path
let of_dune t path = t.places.dune / t.context / path

let rec make_folder path = if not (Sys.file_exists path) then (make_folder (Filename.dirname path); try Unix.mkdir path 0o755 with Unix.Unix_error (EEXIST, _, _) -> ())
let remove file = try Unix.unlink file with Unix.Unix_error _ -> ()

(* A file can be a link to one of dune's, so none is ever written into. And somebody may be reading what is there, so it is one or the other at any
   time: what is new is made beside it, under a name that nobody looks for, and takes its place. *)
let replace ~by file make =
  let beside = by / ("." ^ Filename.basename file) in
  (try make beside with Unix.Unix_error (EEXIST, _, _) -> remove beside; make beside);
  Unix.rename beside file;
  beside

let write_by by file text =
  let make file =
    let out = Unix.out_channel_of_descr (Unix.openfile file [ O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC ] 0o644) in
    Fun.protect ~finally:(fun () -> close_out_noerr out) (fun () -> output_string out text; flush out)
  in
  ignore (replace ~by file make)

let write file text = let folder = Filename.dirname file in make_folder folder; write_by folder file text

let is_link ~of_:from file =
  match (Unix.lstat file, Unix.stat from) with ours, its -> ours.st_ino = its.st_ino && ours.st_dev = its.st_dev | exception Unix.Unix_error _ -> false

(* Two names of the same file stay two when one is to take the place of the other. And to look is a hundred times cheaper than to link: a start finds
   nearly all of an app as the last one left it. *)
let link from file = if not (is_link ~of_:from file) then remove (replace ~by:(Filename.dirname file) file (Unix.link from))
let said_in file = match read file with text -> Some text | exception Sys_error _ -> None
let names_in folder = try Sys.readdir folder with Sys_error _ -> [||]

(* paths in the project, of what the app calls by its own *)
let at home path = if home = "" then path else home / path

let in_app home path =
  if home = "" then Some path
  else
    let prefix = home ^ "/" in
    if String.starts_with ~prefix path then Some (String.sub path (String.length prefix) (String.length path - String.length prefix)) else None

let about_of home path =
  let its (about : Modules.about) = { about with objects = at home about.objects; source = at home about.source } in
  Option.map its (Option.bind (in_app home path) Shape.place)

let apart objects = Filename.dirname objects / "new"

let is_compiled file = List.mem (Filename.extension file) [ ".cmi"; ".cmo" ]
let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)

(* whether dune has made it anew since this was asked last *)
let is_new t file =
  let now = stamp file in
  let known = Hashtbl.find_opt t.seen file = Some now in
  if not known then Hashtbl.replace t.seen file now;
  not known

(* it is no longer what dune has made *)
let touch t (about : Modules.about) = List.iter (fun ending -> Hashtbl.replace t.touched (about.objects / (about.name ^ ending)) ()) [ ".cmi"; ".cmo" ]

(* ---- the modules, as dune has them ---- *)

(* web/a.mlx.pp.ml was web/a.mlx, lib/b.pp.ml was lib/b.ml *)
let source_of prepared =
  let without ending = if String.ends_with ~suffix:ending prepared then Some (String.sub prepared 0 (String.length prepared - String.length ending)) else None in
  match (without ".pp.ml", without ".pp.mli") with
  | Some source, _ -> if Filename.extension source <> "" then source else source ^ ".ml"
  | None, Some source -> source ^ ".mli"
  | None, None -> prepared

(* A folder's module says who is in it. It says something else when one comes or goes. *)
let folder_modules t ~objects within =
  let last list = List.nth list (List.length list - 1) in
  let folder = last within in
  let inside id =
    let about = Modules.about t.modules id in
    let around = if about.is_folder then List.filteri (fun i _ -> i < List.length about.within - 1) about.within else about.within in
    if about.objects <> objects || around = [] || last around <> folder then None
    else
      let n = String.length folder + 2 in
      Some (String.sub about.name n (String.length about.name - n), about.name)
  in
  List.filter_map inside (Modules.below t.modules ~objects folder)

let folders_of (about : Modules.about) = List.mapi (fun i _ -> List.filteri (fun k _ -> k <= i) about.within) about.within

let folder t ~objects within =
  let home = t.places.home in
  let about = Shape.folder ~objects:(Option.get (in_app home objects)) within in
  { about with objects; source = at home about.source }

(* what dune gives its compiler, of all files of the app *)
let prepared_by_dune t =
  let rec below folder all name =
    let path = folder / name in
    if String.ends_with ~suffix:".pp.ml" name || String.ends_with ~suffix:".pp.mli" name then path :: all
    else if name = "" || name.[0] = '.' || name.[0] = '_' || String.contains name '.' then all
    else Array.fold_left (below path) all (names_in (of_dune t path))
  in
  let home = t.places.home in
  let on_top = List.filter (fun name -> String.contains name '.' || List.mem name Picture.looked_at) (Array.to_list (names_in (of_dune t home))) in
  let all = List.fold_left (fun all name -> if home = "" then below "" all name else below home all name) [] on_top in
  List.map (fun path -> if String.starts_with ~prefix:"/" path then String.sub path 1 (String.length path - 1) else path) all

let ocamldep_beside compiler =
  let folder = Filename.dirname compiler in
  match List.find_opt (fun file -> Sys.file_exists (folder / file)) [ "ocamldep.opt"; "ocamldep" ] with Some file -> folder / file | None -> "ocamldep"

let sync t =
  let all = prepared_by_dune t in
  Names.learn t.names ~ocamldep:(Lazy.force t.ocamldep) ~folder:(of_dune t "") all;
  let of_library objects =
    let there_now = Hashtbl.create 64 and interfaces = Hashtbl.create 64 in
    let here = List.filter_map (fun file -> match about_of t.places.home (source_of file) with Some about when about.objects = objects -> Some (file, about) | _ -> None) all in
    let of_interface, of_module = List.partition (fun (file, _) -> Filename.extension file = ".mli") here in
    List.iter (fun (file, (about : Modules.about)) -> Hashtbl.replace interfaces about.name file) of_interface;
    let one (file, (about : Modules.about)) =
      Hashtbl.replace there_now about.name ();
      let interface = Hashtbl.find_opt interfaces about.name in
      let is_other = is_new t (of_dune t file) and has_other = Option.fold ~none:false ~some:(fun file -> is_new t (of_dune t file)) interface in
      let id = Modules.find t.modules ~objects ~name:about.name in
      let had = Option.fold ~none:None ~some:(fun id -> (Modules.about t.modules id).interface) id in
      if is_other || has_other || id = None || had <> Option.map source_of interface || Hashtbl.mem t.touched (objects / (about.name ^ ".cmi")) then begin
        let id = Modules.put t.modules { about with interface = Option.map source_of interface } in
        Modules.names t.modules id (List.concat_map (fun file -> Option.value (Names.said t.names file) ~default:[]) (file :: Option.to_list interface))
      end
    in
    List.iter one of_module;
    let is_gone id = let about = Modules.about t.modules id in about.objects = objects && (not about.is_folder) && not (Hashtbl.mem there_now about.name) in
    List.iter (Modules.remove t.modules) (List.filter is_gone (Modules.all t.modules));
    let of_objects id = let about = Modules.about t.modules id in if about.objects = objects && not about.is_folder then folders_of about else [] in
    let folders = List.sort_uniq compare (List.concat_map of_objects (Modules.all t.modules)) in
    let folders = List.map (fun within -> Modules.put t.modules (folder t ~objects within)) folders in
    let is_left id = let about = Modules.about t.modules id in about.objects = objects && about.is_folder && not (List.mem id folders) in
    List.iter (Modules.remove t.modules) (List.filter is_left (Modules.all t.modules))
  in
  List.iter of_library t.libraries

(* dune never writes into a file that is there, it makes another one: so what is linked stays what it is *)
let take t objects =
  List.iter (fun folder -> make_folder (there t folder)) [ objects; apart objects ];
  Array.iter (fun file -> if is_compiled file && is_new t (of_dune t (objects / file)) then link (of_dune t (objects / file)) (there t (objects / file))) (names_in (of_dune t objects))

(* ---- to begin with ---- *)

(* Looking into a hundred folders of libraries takes the compiler longer than the types of a file do. One folder has a link to the first of
   each name that they have. *)
let one_folder t name folders =
  let place = there t name in
  make_folder place;
  let before = names_in place in
  let taken = Hashtbl.create 512 in
  List.iter
    (fun folder ->
      Array.iter
        (fun file ->
          if Filename.extension file = ".cmi" && not (Hashtbl.mem taken file) then begin
            Hashtbl.replace taken file ();
            let link = place / file and goes_to = folder / file in
            if (try Unix.readlink link <> goes_to with Unix.Unix_error _ -> true) then (remove link; Unix.symlink goes_to link)
          end)
        (names_in folder))
    folders;
  (* of a package that is no longer there *)
  Array.iter (fun file -> if not (Hashtbl.mem taken file) then remove (place / file)) before;
  place

(* where OCaml's own interfaces are *)
let standard : (string, string) Hashtbl.t = Hashtbl.create 1

let standard_of compiler =
  match Hashtbl.find_opt standard compiler with
  | Some folder -> folder
  | None ->
    let from = Unix.open_process_args_in compiler [| compiler; "-where" |] in
    let folder = String.trim (In_channel.input_all from) in
    if Unix.close_process_in from <> WEXITED 0 then failwith (compiler ^ " -where: it does not say");
    Hashtbl.replace standard compiler folder;
    folder

let compiler_of (recipe : Recipe.t) = match recipe.compile with Word program :: _ -> program | _ -> "ocamlc"

(* The packages, and OCaml's own with them: one folder less to look into. Those of the app itself come before them, see [near]. *)
let folders t number (recipe : Recipe.t) =
  let others = List.filter (fun folder -> not (List.mem folder t.libraries)) recipe.visible in
  let whole folder = if Filename.is_relative folder then of_dune t folder else folder in
  let name what = Printf.sprintf ".libraries/%s%d" what number in
  [ "-nostdlib"; "-I"; one_folder t (name "visible") (List.map whole others @ [ standard_of (compiler_of recipe) ]) ]
  @ if recipe.hidden = [] then [] else [ "-H"; one_folder t (name "hidden") (List.map whole recipe.hidden) ]

let key (about : Modules.about) file : kind = (about.objects, Filename.extension file, about.interface <> None)
let sources (about : Modules.about) = about.source :: Option.to_list about.interface

let makers t = if t.libraries = [] then [] else List.filter (fun (maker : Shape.maker) -> maker.on = t.context) Shape.makers

(* dune has a copy of each source, which is linked: a save is compared with it, and a stylesheet names others *)
let mirror t =
  let rec below path =
    let from = t.places.root / path in
    match Sys.is_directory from with
    | true -> Array.iter (fun name -> if name.[0] <> '.' then below (path / name)) (names_in from)
    | false ->
      make_folder (Filename.dirname (there t path));
      if Sys.file_exists (of_dune t path) then link (of_dune t path) (there t path) else write (there t path) (read from)
    | exception Sys_error _ -> ()
  in
  List.iter (fun name -> below (at t.places.home name)) ("server.ml" :: Picture.looked_at)

let create places ~picture ~context ~is_there ~known ~ask ~pool =
  let modules = Modules.create () in
  let own = places.own / context in
  let looks id = let about = Modules.about modules id in try Some (Digest.file (own / about.objects / (about.name ^ ".cmi"))) with Sys_error _ -> None in
  let table () = Hashtbl.create 64 in
  let took = Hashtbl.create 64 in
  (* the routes name all pages, which nobody knows before they are compiled once *)
  let takes id = match Hashtbl.find_opt took id with Some seconds -> seconds | None -> 0.02 +. (0.0002 *. float (List.length (Modules.needs modules id))) in
  (* dune names the folder it builds in like this, so that nothing says where that was *)
  let settings = [ ("BUILD_PATH_PREFIX_MAP", "/workspace_root=" ^ own) ] in
  let is_here (library : Shape.library) = is_there && ((not library.server_only) || context = "default") && Sys.file_exists (places.dune / context / at places.home library.objects) in
  let libraries = List.filter_map (fun (library : Shape.library) -> if is_here library then Some (at places.home library.objects) else None) Shape.libraries in
  let known = List.filter (fun (rule : Recipe.rule) -> rule.context = context) (Recipe.rules ~root:places.rules known) in
  (* dune takes the one in PATH, and [ocamldep] is beside it *)
  let ocamldep = lazy (match List.find_map (fun (rule : Recipe.rule) -> match rule.run with program :: _ when String.starts_with ~prefix:"ocamlc" (Filename.basename program) -> Some program | _ -> None) known with Some compiler -> ocamldep_beside compiler | None -> "ocamldep") in
  let t =
    { places; picture; context; pool; settings; ocamldep; names = Names.create (places.own / (context ^ ".names")); libraries; modules; work = Work.create ~looks ~takes modules; recipes = table (); steps = table (); keys = table (); kept = table (); kept_since = Queue.create (); prepared = table (); stale = table (); named = table (); interfaces = table (); making = table (); not_made = table (); signatures = table (); near = table (); apart = table (); unwritten = table (); took; began = table (); interfaces_begun = table (); touched = table ();
      made = []; seen = table (); is_renamed = false; accepted = table (); looks = Hashtbl.create 256 }
  in
  (* Of an earlier time: whatever is not there is taken from dune when it is needed. What is dune's still, and would be linked again below, stays. *)
  let stays folder path = ((is_compiled path && List.mem folder libraries) || Sys.file_exists (places.root / path)) && is_link ~of_:(of_dune t path) (own / path) in
  let rec clean folder =
    let one name =
      let path = if folder = "" then name else folder / name in
      match Unix.lstat (own / path) with
      | { st_kind = S_DIR; _ } -> clean path
      | { st_kind = S_REG; _ } -> if not (stays folder path) then remove (own / path)
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    Array.iter (fun name -> if name <> ".libraries" && name <> ".near" then one name) (names_in (own / folder))
  in
  clean "";
  List.iter (take t) libraries;
  sync t;
  let all = List.map (Modules.about modules) (Modules.all modules) in
  if is_there && all = [] then failwith "dune has made no modules yet";
  (* one of each kind stands for all: one that dune has spoken of, if there is any *)
  let questions ((about : Modules.about), source) = Recipe.questions ~source ~objects:about.objects ~name:about.name in
  let derive rules ((about : Modules.about), source) = Recipe.derive rules ~context ~source ~objects:about.objects ~name:about.name in
  let named = Hashtbl.create 64 in
  List.iter (fun (rule : Recipe.rule) -> List.iter (fun target -> Hashtbl.replace named target ()) rule.targets) known;
  (* it was asked for all that belongs to one at once, and not all of it has a rule *)
  let from_known one = if Hashtbl.mem named (List.hd (questions one)) then derive known one else None in
  let kinds = Hashtbl.create 8 in
  let one about source =
    let kind = key about source in
    match Hashtbl.find_opt kinds kind with
    | Some (_, Some _) -> ()
    | None -> Hashtbl.replace kinds kind ((about, source), from_known (about, source))
    | Some (_, None) -> Option.iter (fun recipe -> Hashtbl.replace kinds kind ((about, source), Some recipe)) (from_known (about, source))
  in
  List.iter (fun about -> List.iter (one about) (sources about)) all;
  let kinds = List.of_seq (Hashtbl.to_seq kinds) in
  let rules = lazy (Recipe.rules ~root:places.rules (ask (List.concat_map (fun (_, (one, recipe)) -> if recipe = None then questions one else []) kinds))) in
  List.iteri
    (fun number (kind, (one, recipe)) ->
      match if recipe = None then derive (Lazy.force rules) one else recipe with
      | Some recipe -> Hashtbl.replace t.recipes kind { recipe; folders = folders t number recipe }
      | None -> failwith ("dune has no rule for " ^ snd one))
    kinds;
  (* the ppx of the browser's side stands in the folder of the server's *)
  let ppx = places.own / "default" / ".ppx" in
  let dunes = places.dune / "default" / ".ppx" in
  (* it may be there of another build folder *)
  if (try Unix.readlink ppx <> dunes with Unix.Unix_error _ -> true) then (make_folder (Filename.dirname ppx); remove ppx; Unix.symlink dunes ppx);
  let begin_ = function Some (Recipe.Word program :: _) -> Pool.begin_ pool ~folder:own program | _ -> () in
  Hashtbl.iter (fun _ { recipe; _ } -> begin_ recipe.pre; begin_ recipe.ppx) t.recipes;
  mirror t;
  List.iter (fun file -> let path = at places.home file in if Sys.file_exists (of_dune t path) then link (of_dune t path) (there t path)) [ Fennec_layout.Facts.side_file; Shape.facts ];
  t

(* What was made once of the same files is there still: whoever undoes a change waits for nothing. *)
let most_kept = 400

let keep t key outcome =
  if not (Hashtbl.mem t.kept key) then begin
    Hashtbl.replace t.kept key outcome;
    Queue.push key t.kept_since;
    if Queue.length t.kept_since > most_kept then Hashtbl.remove t.kept (Queue.pop t.kept_since)
  end

(* Each compiler reads the whole folder of what is compiled, and whoever changes a name in it waits for all that do. No compiler needs the code
   of another module. So that goes there when none runs any more, and until then it is where it was made. *)
let made_apart t (about : Modules.about) ending = there t (apart about.objects / (about.name ^ ending))
let in_place t (about : Modules.about) ending = there t (about.objects / (about.name ^ ending))

let bring t id =
  if Hashtbl.mem t.apart id then begin
    Hashtbl.remove t.apart id;
    let about = Modules.about t.modules id in
    Unix.rename (made_apart t about ".cmo") (in_place t about ".cmo")
  end

let bring_all t = List.iter (bring t) (List.of_seq (Hashtbl.to_seq_keys t.apart))

(* ---- what a save changes ---- *)

let said t file = said_in (there t file)
let is_interface file = Filename.extension file = ".mli"

let knows t (file, text) =
  match about_of t.places.home file with
  | None -> false
  | Some _ when t.libraries = [] -> true
  (* the other side has it *)
  | Some about when not (List.mem about.objects t.libraries) -> List.exists (fun (library : Shape.library) -> library.server_only && at t.places.home library.objects = about.objects) Shape.libraries && t.context <> "default"
  | Some about -> (
    match (Modules.find t.modules ~objects:about.objects ~name:about.name, text) with
    | None, None -> true
    (* an interface without its module *)
    | None, Some _ when is_interface file -> false
    | _, None -> true
    (* two files for one module: dune says so *)
    | Some id, Some _ when (not (is_interface file)) && (let its = (Modules.about t.modules id).source in its <> file && Sys.file_exists (t.places.root / its)) -> false
    | there_already, Some _ ->
      let its = Option.fold ~none:about ~some:(Modules.about t.modules) there_already in
      let its = if is_interface file then { its with interface = Some file } else { its with source = file } in
      List.for_all (fun file -> Hashtbl.mem t.recipes (key its file)) (sources its))

(* what is new in a file that is one module's; [true] when a module has come or gone *)
let of_module t file text =
  match about_of t.places.home file with
  | Some about when List.mem about.objects t.libraries -> (
    touch t about;
    let there_already = Modules.find t.modules ~objects:about.objects ~name:about.name in
    let is_its file id = let its = Modules.about t.modules id in its.source = file || its.interface = Some file in
    match (there_already, text) with
    | None, None -> false
    | Some id, None when is_interface file ->
      ignore (Modules.put t.modules { (Modules.about t.modules id) with interface = None });
      Work.changed t.work id;
      false
    | Some id, None when is_its file id ->
      let its = Modules.about t.modules id in
      Hashtbl.remove t.apart id;
      Hashtbl.remove t.unwritten id;
      Hashtbl.remove t.interfaces id;
      List.iter (fun ending -> remove (in_place t its ending)) [ ".cmi"; ".cmo" ];
      Work.gone t.work id;
      true
    (* it has moved, and is somewhere else already *)
    | Some _, None -> false
    | Some id, Some _ ->
      let its = Modules.about t.modules id in
      if not (is_its file id) then ignore (Modules.put t.modules (if is_interface file then { its with interface = Some file } else { its with source = file }));
      Work.changed t.work id;
      false
    | None, Some _ -> Work.changed t.work (Modules.put t.modules about); true)
  | _ -> false

(* the modules of the folders around one that has come or gone *)
let around t file =
  match about_of t.places.home file with
  | None -> ()
  | Some about ->
    let one within =
      let its = folder t ~objects:about.objects within in
      match (folder_modules t ~objects:about.objects within, Modules.find t.modules ~objects:its.objects ~name:its.name) with
      | [], None -> ()
      | [], Some id -> Work.gone t.work id
      | _, _ -> Work.changed t.work (Modules.put t.modules its)
    in
    (* the innermost first: whether it is there is what the one around it says *)
    List.iter one (List.rev (folders_of about))

let put_text t file text =
  let before = said t file in
  if before <> text then begin
    Hashtbl.replace t.stale file ();
    (match text with Some text -> write (there t file) text | None -> remove (there t file));
    if of_module t file text then around t file;
    let of_app = Option.get (in_app t.places.home file) in
    List.iter (fun (maker : Shape.maker) -> if maker.reads before of_app <> maker.reads text of_app then begin
          if maker.mode <> "styles" then t.is_renamed <- true;
          Hashtbl.replace t.making maker.mode ()
        end)
      (makers t)
  end

let save t changes =
  let gone, there = List.partition (fun (_, text) -> text = None) changes in
  (* who has moved a file has deleted it and written another one *)
  List.iter (fun (file, text) -> put_text t file text) (there @ gone)

(* ---- the work ---- *)

let fill (about : Modules.about) source folders ?(objects = about.objects) words = Recipe.fill words ~source ~objects ~name:about.name ~opened:about.within ~folders
let names_file t file = there t (Recipe.prepared file ^ ".names")
let recipe t about file = Hashtbl.find t.recipes (key about file)

(* a module that is compiled again though nobody has written in it: what the compiler is given is dune's *)
let fetch t file =
  let prepared = Recipe.prepared file in
  if not (Sys.file_exists (there t prepared)) then begin
    make_folder (Filename.dirname (there t prepared));
    link (of_dune t prepared) (there t prepared);
    Hashtbl.replace t.prepared prepared ()
  end;
  (* an error shows the line *)
  if (not (Sys.file_exists (there t file))) && Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file)

let names_in_source t file =
  if Hashtbl.mem t.named file then Option.value (Option.map Names.in_line (said_in (names_file t file))) ~default:[] else Option.value (Names.said t.names (Recipe.prepared file)) ~default:[]

let prepare t (job : Work.job) (about : Modules.about) =
  let steps file =
    let { recipe; folders } = recipe t about file in
    let prepared = there t (Recipe.prepared file) in
    Hashtbl.replace t.prepared (Recipe.prepared file) ();
    remove prepared;
    let fill words = fill about file folders words in
    let compiler = compiler_of recipe in
    match recipe.ppx with
    (* the interface of a program, which dune writes: it has nothing in it *)
    | None when not about.is_folder -> fetch t file; []
    | None -> write prepared (Shape.folder_text { about with objects = Option.get (in_app t.places.home about.objects) } (folder_modules t ~objects:about.objects about.within)); []
    | Some ppx ->
      Option.fold ~none:[] ~some:(fun pre -> let made = there t (Option.get (Recipe.made file)) in remove made; [ { words = fill pre; output = Some made } ]) recipe.pre
      @ [ { words = fill ppx; output = None }; { words = [ ocamldep_beside compiler; "-modules"; (if is_interface file then "-intf" else "-impl"); Recipe.prepared file ]; output = Some (names_file t file) } ]
  in
  let files = if about.is_folder then sources about else List.filter (Hashtbl.mem t.stale) (sources about) in
  Hashtbl.replace t.steps job.turn (List.concat_map steps files)

(* the first place of a text in another one. These are files of some kilobytes, and what is looked for is rare in them. *)
let find text part =
  let length = String.length part in
  let rec go from =
    match String.index_from_opt text from part.[0] with
    | Some at when at + length <= String.length text -> if String.equal (String.sub text at length) part then Some at else go (at + 1)
    | _ -> None
  in
  if length = 0 then None else go 0

(* At the end of a compiled file stand the names of all modules that it was compiled with, itself among them, each with the digest of its
   signature: behind the name, as one text of 16 bytes. *)
let signature_mark = "\x90\x30"

let signature_in text name =
  let mark = String.capitalize_ascii name ^ signature_mark in
  match find text mark with Some at when at + String.length mark + 16 <= String.length text -> Some (String.sub text (at + String.length mark) 16) | _ -> None

let interface_of t about = in_place t about ".cmi"

let on_disk t id =
  let file = interface_of t (Modules.about t.modules id) in
  let now = stamp file in
  match Hashtbl.find_opt t.looks file with
  | Some (seen, looks) when seen = now -> looks
  | _ ->
    let looks = try Digest.file file with Sys_error _ -> "none" in
    Hashtbl.replace t.looks file (now, looks);
    looks

let looks t id = match Hashtbl.find_opt t.unwritten id with Some (_, looks) -> looks | None -> on_disk t id

(* the same, of what has just been put there *)
let looks_now t about text =
  let file = interface_of t about and looks = Digest.string text in
  Hashtbl.replace t.looks file (stamp file, looks);
  looks

(* all that a compiler of this one can come to read *)
let each_need t id f =
  let seen = Hashtbl.create 64 in
  let rec go id = List.iter (fun need -> if not (Hashtbl.mem seen need) then (Hashtbl.replace seen need (); f need; go need)) (Modules.needs t.modules id) in
  Hashtbl.replace seen id ();
  go id

let write_for t id =
  let one id =
    Option.iter
      (fun (text, looks) ->
        Hashtbl.remove t.unwritten id;
        let about = Modules.about t.modules id in
        let file = interface_of t about in
        write_by (there t (apart about.objects)) file text;
        Hashtbl.replace t.looks file (stamp file, looks))
      (Hashtbl.find_opt t.unwritten id)
  in
  if Hashtbl.length t.unwritten > 0 then each_need t id one

(* A compiler lists each folder that it may look into before it does anything. In an app of 4,400 modules that takes longer than the rest of its work, for a dozen files that it reads.
   So a module has a folder of its own with a link to each interface that it can come to read, by the way from there: what is behind it is always the one of now. *)
let near t id =
  let about = Modules.about t.modules id in
  let folder = ".near" / about.objects / about.name in
  let up = String.concat "/" (List.map (Fun.const "..") (String.split_on_char '/' folder)) in
  let there_now =
    match Hashtbl.find_opt t.near id with
    | Some links -> links
    | None ->
      let links = Hashtbl.create 32 in
      make_folder (there t folder);
      Array.iter (fun name -> Hashtbl.replace links name (try Unix.readlink (there t (folder / name)) with Unix.Unix_error _ -> "")) (names_in (there t folder));
      Hashtbl.replace t.near id links;
      links
  in
  let wanted = Hashtbl.create 32 in
  each_need t id (fun need -> let its = Modules.about t.modules need in Hashtbl.replace wanted (its.name ^ ".cmi") (up / its.objects / (its.name ^ ".cmi")));
  let gone = Hashtbl.fold (fun name goes_to all -> if Hashtbl.find_opt wanted name = Some goes_to then all else name :: all) there_now [] in
  List.iter (fun name -> remove (there t (folder / name)); Hashtbl.remove there_now name) gone;
  Hashtbl.iter (fun name goes_to -> if not (Hashtbl.mem there_now name) then (Unix.symlink goes_to (there t (folder / name)); Hashtbl.replace there_now name goes_to)) wanted;
  [ "-I"; folder ]

let compile t (job : Work.job) (about : Modules.about) =
  bring t job.id;
  List.iter (fetch t) (sources about);
  let of_source file = Digest.to_hex (Digest.file (there t (Recipe.prepared file))) in
  let with_ ids = List.map (looks t) ids in
  let needs = with_ (Modules.needs t.modules job.id) in
  let of_interface file = String.concat " " (of_source file :: with_ (Modules.meaning t.modules job.id (names_in_source t file))) in
  let interface = Option.map of_interface about.interface in
  Hashtbl.replace t.keys job.turn (Digest.to_hex (Digest.string (String.concat " " ((about.objects :: about.name :: List.map of_source (sources about)) @ needs))));
  (* The others see it when it is done. A folder's module says in which folder it was made, so it is made in its place; it is nobody's until then. *)
  let objects = if about.is_folder then about.objects else apart about.objects in
  if about.is_folder then touch t about;
  let near = near t job.id in
  let one file = let { recipe; folders } = recipe t about file in { words = fill about file (near @ folders) ~objects recipe.compile; output = None } in
  (* the interface first: the compiler looks for it beside what it makes. It is there already when neither it nor what it names is another one *)
  let is_there = interface <> None && Hashtbl.find_opt t.interfaces job.id = interface in
  if is_there then link (interface_of t about) (made_apart t about ".cmi");
  Hashtbl.remove t.interfaces job.id;
  Option.iter (Hashtbl.replace t.interfaces_begun job.turn) interface;
  Hashtbl.replace t.steps job.turn (List.map one (if is_there then [ about.source ] else List.rev (sources about)));
  (* what was there before is what the others were compiled with *)
  if not (Hashtbl.mem t.signatures job.id) then Option.iter (Hashtbl.replace t.signatures job.id) (Option.bind (said_in (interface_of t about)) (fun text -> signature_in text about.name));
  (* there it can be a link to dune's *)
  if about.is_folder then List.iter (fun ending -> remove (in_place t about ending)) [ ".cmi"; ".cmo" ]

let forget t (job : Work.job) = Hashtbl.remove t.steps job.turn; Hashtbl.remove t.keys job.turn; Hashtbl.remove t.began job.turn; Hashtbl.remove t.interfaces_begun job.turn

(* When a signature has changed, all that were compiled with it have to be compiled again, and those that need them. What will nearly always come out
   is the interface that is there with the new digest in it. So that is what they have from now on, and nobody has to wait for one after another. *)
let expected t id ~was ~is =
  let known = Hashtbl.create 64 in
  let rec reach id = List.iter (fun other -> if not (Hashtbl.mem known other) then (Hashtbl.replace known other (); reach other)) (Modules.needed_by t.modules id) in
  reach id;
  let one other () all =
    let about = Modules.about t.modules other in
    if other = id || about.is_folder then all
    else
      match match Hashtbl.find_opt t.unwritten other with Some (text, _) -> Some text | None -> said_in (interface_of t about) with
      | None -> all
      | Some text -> (
        match find text (signature_mark ^ was) with
        | None -> all
        | Some at ->
          let text = String.concat "" [ String.sub text 0 (at + 2); is; String.sub text (at + 18) (String.length text - at - 18) ] in
          let looks = Digest.string text in
          Hashtbl.replace t.unwritten other (text, looks);
          touch t about;
          (other, looks) :: all)
  in
  Hashtbl.fold one known []

(* A finished module goes where the others find it: from where it was made, or [again] as it was kept. A folder's is there already. *)
let finish_compile t (job : Work.job) (about : Modules.about) ?(again = false) (interface, code) =
  touch t about;
  Hashtbl.remove t.unwritten job.id;
  let place = in_place t about in
  let before = Hashtbl.find_opt t.signatures job.id in
  let now = signature_in interface about.name in
  let is_there ending text = said_in (place ending) = Some text in
  let is_known = (not about.is_folder) && is_there ".cmi" interface in
  (* A comment, or what somebody has taken back: the server that runs has just this one *)
  if not (is_known && is_there ".cmo" code) then begin
    t.made <- job.id :: List.filter (( <> ) job.id) t.made;
    if again then (write (place ".cmi") interface; write (place ".cmo") code)
    else if not about.is_folder then begin
      if not is_known then Unix.rename (made_apart t about ".cmi") (place ".cmi");
      Hashtbl.replace t.apart job.id ()
    end
  end;
  Option.iter (Hashtbl.replace t.signatures job.id) now;
  Option.iter (Hashtbl.replace t.interfaces job.id) (Hashtbl.find_opt t.interfaces_begun job.turn);
  let expected = match (before, now) with Some was, Some is when was <> is -> expected t job.id ~was ~is | _ -> [] in
  forget t job;
  Work.compiled t.work job (Ok { looks = looks_now t about interface; expected })

let finish_prepare t (job : Work.job) (about : Modules.about) =
  forget t job;
  let done_ file = if Hashtbl.mem t.stale file then (Hashtbl.remove t.stale file; Hashtbl.replace t.named file ()) in
  List.iter done_ (sources about);
  Work.prepared t.work job (Ok (if about.is_folder then [] else List.concat_map (names_in_source t) (sources about)))

(* the next program of a job, or its end *)
let go_on t (job : Work.job) about =
  match (Hashtbl.find_opt t.steps job.turn, job.what) with
  | Some ({ words; output } :: _), what ->
    if what = Compile then (write_for t job.id; if not (Hashtbl.mem t.began job.turn) then Hashtbl.replace t.began job.turn (Unix.gettimeofday ()));
    Pool.start t.pool (t.context, job) ~folder:(t.places.own / t.context) ~settings:t.settings ?output words
  | _, Prepare -> finish_prepare t job about
  | _, Compile ->
    let made = if about.is_folder then in_place t about else made_apart t about in
    let outcome = (read (made ".cmi"), read (made ".cmo")) in
    Option.iter (fun since -> Hashtbl.replace t.took job.id (Unix.gettimeofday () -. since)) (Hashtbl.find_opt t.began job.turn);
    Option.iter (fun key -> keep t key outcome) (Hashtbl.find_opt t.keys job.turn);
    finish_compile t job about outcome

let heard t (job : Work.job) (ending : Pool.ending) =
  if ending.ok && String.trim ending.said <> "" then Hashtbl.replace t.accepted (Modules.about t.modules job.id).source ending.said;
  if Work.is_wanted t.work job then begin
    let about = Modules.about t.modules job.id in
    match (Hashtbl.find_opt t.steps job.turn, job.what) with
    | Some (_ :: rest), _ when ending.ok -> Hashtbl.replace t.steps job.turn rest; go_on t job about
    | _, Prepare -> forget t job; Work.prepared t.work job (Error ending.said)
    | _, Compile -> forget t job; Work.compiled t.work job (Error ending.said)
  end
  else forget t job

(* ---- what is made of the whole app ---- *)

let take_over t goes_to text =
  let file = at t.places.home goes_to in
  let before = match said t file with Some text -> Some text | None -> said_in (of_dune t file) in
  if before <> Some text then
    if goes_to = Shape.facts then begin
      write (there t file) text;
      let concerns = Shape.concerns ~before:(Fennec_layout.Facts.of_string (Option.value before ~default:"")) ~now:(Fennec_layout.Facts.of_string text) in
      let is_concerned id =
        let about = Modules.about t.modules id in
        let file = Option.get (in_app t.places.home about.source) in
        let text () = Option.value ((Picture.tree t.picture).read file) ~default:"" in
        (not about.is_folder) && concerns ~text file
      in
      let changed id = List.iter (fun file -> Hashtbl.replace t.stale file ()) (sources (Modules.about t.modules id)); Work.changed t.work id in
      List.iter changed (List.filter is_concerned (Modules.all t.modules))
    end
    else (Hashtbl.replace t.stale file (); write (there t file) text; if of_module t file (Some text) then around t file)

let make t =
  let one (maker : Shape.maker) =
    if Hashtbl.mem t.making maker.mode then begin
      Hashtbl.remove t.making maker.mode;
      match maker.make t.picture with
      | made -> Hashtbl.remove t.not_made maker.mode; List.iter (fun (file, text) -> take_over t (maker.goes_to file) text) made
      | exception Failure why -> Hashtbl.replace t.not_made maker.mode (if Fennec_plumbing.Mistake.has_place why then why else "fennec: " ^ why)
    end
  in
  List.iter one (makers t)

let rec start t =
  if Pool.has_room t.pool then Option.iter (fun job -> begin_job t job; start t) (Work.start t.work)

and begin_job t job =
  let about = Modules.about t.modules job.id in
  match job.what with
  | Prepare -> prepare t job about; go_on t job about
  | Compile -> (
    compile t job about;
    match Hashtbl.find_opt t.kept (Hashtbl.find t.keys job.turn) with
    | Some outcome -> finish_compile t job about ~again:true outcome
    | None -> go_on t job about)

let step t =
  Pool.stop t.pool (fun (context, job) -> context = t.context && not (Work.is_wanted t.work job));
  (* what the compiler can do meanwhile, it does *)
  start t;
  if Hashtbl.length t.making > 0 then (make t; start t);
  if Work.is_done t.work then bring_all t

let is_done t = Work.is_done t.work && Hashtbl.length t.making = 0

let wrong t =
  Hashtbl.fold (fun _ said all -> { file = at t.places.home "web"; said } :: all) t.not_made []
  @ List.map (fun (id, said) -> { file = (Modules.about t.modules id).source; said }) (Work.wrong t.work)

let made t = let made = List.filter (Modules.is_there t.modules) t.made in t.made <- []; List.rev_map (Modules.about t.modules) made
let warned t = let all = Hashtbl.fold (fun file said all -> { file; said } :: all) t.accepted [] in Hashtbl.reset t.accepted; List.sort compare all
let modules t = t.modules
let is_renamed t = let is = t.is_renamed in t.is_renamed <- false; is
let compiled t about = in_place t about ".cmo"

(* ---- dune has the last word ---- *)

let same a b = match (read a, read b) with a, b -> String.equal a b | exception Sys_error _ -> false

let agrees t ~missed =
  bring_all t;
  List.iter Hashtbl.reset [ t.stale; t.named ];
  Hashtbl.reset t.unwritten;
  Hashtbl.reset t.interfaces;
  let of_library objects =
    let looked file =
      let from = of_dune t (objects / file) and own = there t (objects / file) in
      if is_compiled file && (is_new t from || Hashtbl.mem t.touched (objects / file)) then begin
        let is_same = same from own in
        if not is_same then link from own;
        Some (objects / file, is_same)
      end
      else None
    in
    let of_dune = names_in (of_dune t objects) in
    (* what is there only here is a mistake as well *)
    let too_much = List.filter (fun file -> is_compiled file && not (Array.mem file of_dune)) (Array.to_list (names_in (there t objects))) in
    List.iter (fun file -> remove (there t (objects / file))) too_much;
    List.filter_map looked (Array.to_list of_dune) @ List.map (fun file -> (objects / file, false)) too_much
  in
  let compared = List.concat_map of_library t.libraries in
  (* most are links to what dune has made, and that is what it was *)
  let prepared = Hashtbl.fold (fun file () all -> file :: all) t.prepared [] in
  List.iter (fun file -> if stamp (there t file) <> stamp (of_dune t file) then (remove (there t file); Hashtbl.remove t.prepared file)) prepared;
  let is_there file = Sys.file_exists (t.places.root / file) in
  List.iter (fun file -> remove (there t file); if is_there file then if Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file) else write (there t file) (read (t.places.root / file))) missed;
  let made = if t.libraries = [] then [] else List.map (at t.places.home) Shape.made in
  List.iter (fun file -> remove (there t file); if Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file)) made;
  Hashtbl.reset t.making;
  Hashtbl.reset t.not_made;
  Work.settle t.work;
  Hashtbl.reset t.signatures;
  sync t;
  Hashtbl.reset t.touched;
  compared
