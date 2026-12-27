type places = { root : string; home : string; dune : string; own : string; rules : string; fennec : string }

type recipes = { recipe : Recipe.t; folders : string list }
type change = string * string option

type task = Module of Work.job | Making of { mode : string; turn : int }
type pool = (string * task) Pool.t
(* What the commands of two files have in common: the library, the extension, and whether the module has an interface. *)
type kind = string * string * bool
type step = { words : string list; output : string option }

type t = {
  places : places;
  context : string;
  pool : pool;
  libraries : string list; (* those that this side has, by their folders of compiled modules *)
  modules : Modules.t;
  work : Work.t;
  env : string array;
  recipes : (kind, recipes) Hashtbl.t;
  steps : (int, step list) Hashtbl.t; (* what is left of a job that runs, by its turn *)
  keys : (int, string) Hashtbl.t; (* what a job's outcome is kept by *)
  kept : string Queue.t;
  prepared : (string, unit) Hashtbl.t; (* what the compiler is given, where it is not dune's of today *)
  making : (string, int option) Hashtbl.t; (* makers that have to run, by their mode, or run already *)
  not_made : (string, string) Hashtbl.t; (* what is wrong, by the mode of the maker *)
  touched : (string, unit) Hashtbl.t; (* compiled files that are, or were, others than dune had when it was asked last *)
  signatures : (Modules.id, string) Hashtbl.t; (* of those compiled here, as the others were compiled with them *)
  mutable made : Modules.id list;
  seen : (string, float * int) Hashtbl.t; (* dune's files as they were looked at last *)
  mutable turn : int;
  mutable is_renamed : bool;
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
let replace file make =
  let beside = Filename.dirname file / ("." ^ Filename.basename file) in
  remove beside;
  make beside;
  Unix.rename beside file;
  (* two names of the same file stay two *)
  remove beside

let write file text = make_folder (Filename.dirname file); replace file (fun file -> Out_channel.with_open_bin file (fun out -> Out_channel.output_string out text))
let link from file = replace file (Unix.link from)
let said_in file = match read file with text -> Some text | exception Sys_error _ -> None
let names_in folder = try Sys.readdir folder with Sys_error _ -> [||]

(* web/a.mlx.pp.ml: Card Fur — what ocamldep says, and dune keeps *)
let named line =
  match String.index_opt line ':' with
  | None -> None
  | Some i -> Some (String.sub line 0 i, List.filter (( <> ) "") (String.split_on_char ' ' (String.trim (String.sub line (i + 1) (String.length line - i - 1)))))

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

let first_line file = match In_channel.with_open_bin file In_channel.input_line with Some line -> named line | None -> None | exception Sys_error _ -> None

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
  List.filter_map inside (Modules.all t.modules)

let folders_of (about : Modules.about) = List.mapi (fun i _ -> List.filteri (fun k _ -> k <= i) about.within) about.within

let folder t ~objects within =
  let home = t.places.home in
  let about = Shape.folder ~objects:(Option.get (in_app home objects)) within in
  { about with objects; source = at home about.source }

let sync t =
  let of_library objects =
    let descriptions = of_dune t (Filename.dirname objects) in
    let there_now = Hashtbl.create 64 in
    let one file =
      if String.ends_with ~suffix:".impl.d" file then begin
        let name = String.sub file 0 (String.length file - String.length ".impl.d") in
        Hashtbl.replace there_now name ();
        let interface = descriptions / (name ^ ".intf.d") in
        let anew = is_new t (descriptions / file) in
        if is_new t interface || anew || Hashtbl.mem t.touched (objects / (name ^ ".cmi")) then
          match first_line (descriptions / file) with
          | None -> ()
          | Some (prepared, says) -> (
            let said_there = first_line interface in
            match about_of t.places.home (source_of prepared) with
            | Some about when about.name = name ->
              let id = Modules.put t.modules { about with interface = Option.map (fun (file, _) -> source_of file) said_there } in
              Modules.names t.modules id (says @ Option.fold ~none:[] ~some:snd said_there)
            | _ -> failwith (source_of prepared ^ " is not where a file of an app is"))
      end
    in
    Array.iter one (names_in descriptions);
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
  make_folder (there t objects);
  Array.iter (fun file -> if is_compiled file && is_new t (of_dune t (objects / file)) then link (of_dune t (objects / file)) (there t (objects / file))) (names_in (of_dune t objects))

(* ---- to begin with ---- *)

(* Looking into a hundred folders of libraries takes the compiler longer than the types of a file do. One folder has a link to the first of
   each name that they have. *)
let one_folder t name folders =
  let place = there t name in
  make_folder place;
  let taken = Hashtbl.create 512 in
  List.iter
    (fun folder ->
      Array.iter
        (fun file ->
          if Filename.extension file = ".cmi" && not (Hashtbl.mem taken file) then begin
            Hashtbl.replace taken file ();
            let link = place / file in
            remove link;
            Unix.symlink (folder / file) link
          end)
        (names_in folder))
    folders;
  place

let folders t number (recipe : Recipe.t) =
  (* those of the app itself come first, and what is in them changes *)
  let own, others = List.partition (fun folder -> List.mem folder t.libraries) recipe.visible in
  let whole folder = if Filename.is_relative folder then of_dune t folder else folder in
  let name what = Printf.sprintf ".libraries/%s%d" what number in
  List.concat_map (fun folder -> [ "-I"; folder ]) own
  @ (if others = [] then [] else [ "-I"; one_folder t (name "visible") (List.map whole others) ])
  @ if recipe.hidden = [] then [] else [ "-H"; one_folder t (name "hidden") (List.map whole recipe.hidden) ]

let key (about : Modules.about) file : kind = (about.objects, Filename.extension file, about.interface <> None)
let sources (about : Modules.about) = about.source :: Option.to_list about.interface

(* the folder where the makers run: it has the folders of the app in it, and what they make stays there until it is looked at *)
let makers_folder t = t.places.own / "made" / t.context / t.places.home
let makers t = if t.libraries = [] then [] else List.filter (fun (maker : Shape.maker) -> maker.on = t.context) Shape.makers

(* dune has a copy of each source, which is linked, for the makers read all of them, and a stylesheet names others *)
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
  make_folder (makers_folder t);
  List.iter
    (fun name ->
      below (at t.places.home name);
      let shown = makers_folder t / name in
      remove shown;
      Unix.symlink (there t (at t.places.home name)) shown)
    ("server.ml" :: Shape.read_by_makers)

let create places ~context ~is_there ~ask ~pool =
  let modules = Modules.create () in
  let own = places.own / context in
  let looks id = let about = Modules.about modules id in try Some (Digest.file (own / about.objects / (about.name ^ ".cmi"))) with Sys_error _ -> None in
  let table () = Hashtbl.create 64 in
  (* dune names the folder it builds in like this, so that nothing says where that was *)
  let map = "BUILD_PATH_PREFIX_MAP" in
  let others = List.filter (fun set -> not (String.starts_with ~prefix:(map ^ "=") set)) (Array.to_list (Unix.environment ())) in
  let env = Array.of_list ((map ^ "=/workspace_root=" ^ own) :: others) in
  let is_here (library : Shape.library) = is_there && ((not library.server_only) || context = "default") && Sys.file_exists (places.dune / context / at places.home library.objects) in
  let libraries = List.filter_map (fun (library : Shape.library) -> if is_here library then Some (at places.home library.objects) else None) Shape.libraries in
  let t =
    { places; context; pool; env; libraries; modules; work = Work.create ~looks modules; recipes = table (); steps = table (); keys = table (); kept = Queue.create (); prepared = table (); making = table (); not_made = table (); signatures = table (); touched = table ();
      made = []; seen = table (); turn = 0; is_renamed = false; accepted = table () }
  in
  List.iter (fun folder -> make_folder (there t folder)) [ "new"; "kept" ];
  Array.iter (fun file -> remove (there t ("kept" / file))) (names_in (there t "kept"));
  (* of an earlier time: whatever is not there is taken from dune when it is needed *)
  let rec clean folder =
    Array.iter
      (fun name -> let path = folder / name in if name <> ".libraries" && name <> "kept" then match Unix.lstat path with { st_kind = S_DIR; _ } -> clean path | { st_kind = S_REG; _ } -> remove path | _ -> () | exception Unix.Unix_error _ -> ())
      (names_in folder)
  in
  clean own;
  List.iter (take t) libraries;
  sync t;
  let all = List.map (Modules.about modules) (Modules.all modules) in
  if is_there && all = [] then failwith "dune has made no modules yet";
  (* one of each kind stands for all *)
  let kinds = Hashtbl.create 8 in
  List.iter (fun about -> List.iter (fun file -> if not (Hashtbl.mem kinds (key about file)) then Hashtbl.replace kinds (key about file) (about, file)) (sources about)) all;
  let kinds = List.of_seq (Hashtbl.to_seq kinds) in
  let question (_, ((about : Modules.about), source)) = Recipe.questions ~source ~objects:about.objects ~name:about.name in
  let rules = Recipe.rules ~root:places.rules (ask (List.concat_map question kinds)) in
  List.iteri
    (fun number (kind, ((about : Modules.about), source)) ->
      match Recipe.derive rules ~context ~source ~objects:about.objects ~name:about.name with
      | Some recipe -> Hashtbl.replace t.recipes kind { recipe; folders = folders t number recipe }
      | None -> failwith ("dune has no rule for " ^ source))
    kinds;
  (* the ppx of the browser's side stands in the folder of the server's *)
  let ppx = places.own / "default" / ".ppx" in
  if not (Sys.file_exists ppx) then (make_folder (Filename.dirname ppx); Unix.symlink (places.dune / "default" / ".ppx") ppx);
  mirror t;
  List.iter (fun file -> let path = at places.home file in if Sys.file_exists (of_dune t path) then link (of_dune t path) (there t path)) [ Fennec_layout.Facts.side_file; Shape.facts ];
  t

(* a program of OCaml's lies beside the compiler *)
let beside program name =
  let folder = Filename.dirname program in
  match List.find_opt (fun file -> Sys.file_exists (folder / file)) [ name ^ ".opt"; name ] with Some file -> folder / file | None -> name

(* What was made once of the same files is there still: whoever undoes a change waits for nothing. *)
let most_kept = 400

let keep t name from =
  let place = there t ("kept" / name) in
  if not (Sys.file_exists place) then begin
    Unix.link from place;
    Queue.push place t.kept;
    if Queue.length t.kept > most_kept then remove (Queue.pop t.kept)
  end

let kept t name = let place = there t ("kept" / name) in if Sys.file_exists place then Some place else None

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
      List.iter (fun ending -> remove (there t (its.objects / (its.name ^ ending)))) [ ".cmi"; ".cmo" ];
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
    (match text with Some text -> write (there t file) text | None -> remove (there t file));
    if of_module t file text then around t file;
    let of_app = Option.get (in_app t.places.home file) in
    List.iter (fun (maker : Shape.maker) -> if maker.reads before of_app <> maker.reads text of_app then begin
          if maker.makes <> [] && List.mem_assoc Shape.facts maker.makes then t.is_renamed <- true;
          Hashtbl.replace t.making maker.mode None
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
    Hashtbl.replace t.prepared (there t prepared) ()
  end;
  (* an error shows the line *)
  if (not (Sys.file_exists (there t file))) && Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file)

let prepare t (job : Work.job) (about : Modules.about) =
  let steps file =
    let { recipe; folders } = recipe t about file in
    let prepared = there t (Recipe.prepared file) in
    Hashtbl.replace t.prepared prepared ();
    remove prepared;
    let fill words = fill about file folders words in
    let compiler = match recipe.compile with Word program :: _ -> program | _ -> "ocamlc" in
    match recipe.ppx with
    (* the interface of a program, which dune writes: it has nothing in it *)
    | None when not about.is_folder -> fetch t file; []
    | None -> write prepared (Shape.folder_text { about with objects = Option.get (in_app t.places.home about.objects) } (folder_modules t ~objects:about.objects about.within)); []
    | Some ppx ->
      Option.fold ~none:[] ~some:(fun pre -> let made = there t (Option.get (Recipe.made file)) in remove made; [ { words = fill pre; output = Some made } ]) recipe.pre
      @ [ { words = fill ppx; output = None }; { words = [ beside compiler "ocamldep"; "-modules"; (if is_interface file then "-intf" else "-impl"); Recipe.prepared file ]; output = Some (names_file t file) } ]
  in
  Hashtbl.replace t.steps job.turn (List.concat_map steps (sources about))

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

let looks t id = let about = Modules.about t.modules id in try Digest.to_hex (Digest.file (there t (about.objects / (about.name ^ ".cmi")))) with Sys_error _ -> "none"

let compile t (job : Work.job) (about : Modules.about) =
  List.iter (fetch t) (sources about);
  let of_source file = Digest.to_hex (Digest.file (there t (Recipe.prepared file))) in
  let needs = List.map (looks t) (Modules.needs t.modules job.id) in
  Hashtbl.replace t.keys job.turn (Digest.to_hex (Digest.string (String.concat " " ((about.objects :: about.name :: List.map of_source (sources about)) @ needs))));
  (* The others see it when it is done. A folder's module says in which folder it was made, so it is made in its place; it is nobody's until then. *)
  let objects = if about.is_folder then about.objects else "new" in
  if about.is_folder then touch t about;
  let one file = let { recipe; folders } = recipe t about file in { words = fill about file folders ~objects recipe.compile; output = None } in
  (* the interface first: the compiler looks for it beside what it makes *)
  Hashtbl.replace t.steps job.turn (List.map one (List.rev (sources about)));
  (* what was there before is what the others were compiled with *)
  if not (Hashtbl.mem t.signatures job.id) then Option.iter (Hashtbl.replace t.signatures job.id) (Option.bind (said_in (there t (about.objects / (about.name ^ ".cmi")))) (fun text -> signature_in text about.name));
  List.iter (fun ending -> remove (there t (objects / (about.name ^ ending)))) [ ".cmi"; ".cmo" ]

let forget t (job : Work.job) = Hashtbl.remove t.steps job.turn; Hashtbl.remove t.keys job.turn

let interface_of t (about : Modules.about) = there t (about.objects / (about.name ^ ".cmi"))

(* When a signature has changed, all that were compiled with it have to be compiled again, and those that need them. What will nearly always come out
   is the interface that is there with the new digest in it. So they get that at once, and nobody has to wait for one after another. *)
let expected t id ~was ~is =
  let known = Hashtbl.create 64 in
  let rec reach id = List.iter (fun other -> if not (Hashtbl.mem known other) then (Hashtbl.replace known other (); reach other)) (Modules.needed_by t.modules id) in
  reach id;
  let one other () all =
    let about = Modules.about t.modules other in
    let file = interface_of t about in
    if other = id || about.is_folder then all
    else
      match said_in file with
      | None -> all
      | Some text -> (
        match find text (signature_mark ^ was) with
        | None -> all
        | Some at ->
          let text = String.concat "" [ String.sub text 0 (at + 2); is; String.sub text (at + 18) (String.length text - at - 18) ] in
          write file text;
          touch t about;
          (other, Digest.string text) :: all)
  in
  Hashtbl.fold one known []

(* a finished module goes where the others find it *)
let finish_compile t (job : Work.job) (about : Modules.about) from =
  touch t about;
  let place ending = there t (about.objects / (about.name ^ ending)) in
  let text = read (from ".cmi") in
  let before = Hashtbl.find_opt t.signatures job.id in
  let now = signature_in text about.name in
  (* A comment, or what somebody has taken back: the server that runs has just this one *)
  let is_same ending = from ending <> place ending && (try read (from ending) = read (place ending) with Sys_error _ -> false) in
  if not (is_same ".cmi" && is_same ".cmo") then t.made <- job.id :: List.filter (( <> ) job.id) t.made;
  if from ".cmi" <> place ".cmi" then List.iter (fun ending -> link (from ending) (place ending)) [ ".cmi"; ".cmo" ];
  Option.iter (Hashtbl.replace t.signatures job.id) now;
  let expected = match (before, now) with Some was, Some is when was <> is -> expected t job.id ~was ~is | _ -> [] in
  forget t job;
  Work.compiled t.work job (Ok { looks = Digest.string text; expected })

let finish_prepare t (job : Work.job) (about : Modules.about) =
  let names file = match first_line (names_file t file) with Some (_, names) -> names | None -> [] in
  forget t job;
  Work.prepared t.work job (Ok (if about.is_folder then [] else List.concat_map names (sources about)))

(* the next program of a job, or its end *)
let go_on t (job : Work.job) about =
  match (Hashtbl.find_opt t.steps job.turn, job.what) with
  | Some ({ words; output } :: _), _ -> Pool.start t.pool (t.context, Module job) ~folder:(t.places.own / t.context) ~env:t.env ?output words
  | _, Prepare -> finish_prepare t job about
  | _, Compile ->
    let made ending = there t ((if about.is_folder then about.objects else "new") / (about.name ^ ending)) in
    Option.iter (fun key -> List.iter (fun ending -> keep t (key ^ ending) (made ending)) [ ".cmi"; ".cmo" ]) (Hashtbl.find_opt t.keys job.turn);
    finish_compile t job about made

let heard_of_module t (job : Work.job) (ending : Pool.ending) =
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

let is_wanted_making t mode turn = Hashtbl.find_opt t.making mode = Some (Some turn)

let take_over t (made, goes_to) =
  let file = at t.places.home goes_to in
  match read (makers_folder t / made) with
  | exception Sys_error _ -> ()
  | text ->
    let before = match said t file with Some text -> Some text | None -> (try Some (read (of_dune t file)) with Sys_error _ -> None) in
    if before <> Some text then
      if goes_to = Shape.facts then begin
        write (there t file) text;
        let is_concerned id =
          let about = Modules.about t.modules id in
          (not about.is_folder) && Shape.concerns ~before:(Option.value before ~default:"") ~now:text (Option.get (in_app t.places.home about.source))
        in
        List.iter (Work.changed t.work) (List.filter is_concerned (Modules.all t.modules))
      end
      else (write (there t file) text; if of_module t file (Some text) then around t file)

let heard_of_maker t mode turn (ending : Pool.ending) =
  if is_wanted_making t mode turn then begin
    Hashtbl.remove t.making mode;
    if ending.ok then begin
      Hashtbl.remove t.not_made mode;
      List.iter (fun (maker : Shape.maker) -> if maker.mode = mode then List.iter (take_over t) maker.makes) (makers t)
    end
    else Hashtbl.replace t.not_made mode ending.said
  end

let heard t task ending = match task with Module job -> heard_of_module t job ending | Making { mode; turn } -> heard_of_maker t mode turn ending

let rec step t =
  let is_unwanted = function
    | context, _ when context <> t.context -> false
    | _, Module job -> not (Work.is_wanted t.work job)
    | _, Making { mode; turn } -> not (is_wanted_making t mode turn)
  in
  Pool.stop t.pool is_unwanted;
  let making = List.filter (fun (maker : Shape.maker) -> Hashtbl.find_opt t.making maker.mode = Some None) (makers t) in
  if Pool.has_room t.pool then
    match (making, Work.start t.work) with
    | maker :: _, started ->
      t.turn <- t.turn + 1;
      Hashtbl.replace t.making maker.mode (Some t.turn);
      Pool.start t.pool (t.context, Making { mode = maker.mode; turn = t.turn }) ~folder:(makers_folder t) [ t.places.fennec; "app-files"; maker.mode ];
      Option.iter (begin_job t) started;
      step t
    | [], Some job -> begin_job t job; step t
    | [], None -> ()

and begin_job t job =
  let about = Modules.about t.modules job.id in
  match job.what with
  | Prepare -> prepare t job about; go_on t job about
  | Compile -> (
    compile t job about;
    let key = Hashtbl.find t.keys job.turn in
    match (kept t (key ^ ".cmi"), kept t (key ^ ".cmo")) with
    | Some _, Some _ -> finish_compile t job about (fun ending -> there t ("kept" / (key ^ ending)))
    | _ -> go_on t job about)

let is_done t = Work.is_done t.work && Hashtbl.length t.making = 0

let wrong t =
  Hashtbl.fold (fun _ said all -> { file = at t.places.home "web"; said } :: all) t.not_made []
  @ List.map (fun (id, said) -> { file = (Modules.about t.modules id).source; said }) (Work.wrong t.work)

let made t = let made = List.filter (Modules.is_there t.modules) t.made in t.made <- []; List.rev_map (Modules.about t.modules) made
let warned t = let all = Hashtbl.fold (fun file said all -> { file; said } :: all) t.accepted [] in Hashtbl.reset t.accepted; List.sort compare all
let modules t = t.modules
let is_renamed t = let is = t.is_renamed in t.is_renamed <- false; is
let compiled t (about : Modules.about) = there t (about.objects / (about.name ^ ".cmo"))

(* ---- dune has the last word ---- *)

let same a b = match (read a, read b) with a, b -> String.equal a b | exception Sys_error _ -> false

let agrees t ~missed =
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
  Hashtbl.iter (fun file () -> remove file) t.prepared;
  Hashtbl.reset t.prepared;
  let is_there file = Sys.file_exists (t.places.root / file) in
  List.iter (fun file -> remove (there t file); if is_there file then if Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file) else write (there t file) (read (t.places.root / file))) missed;
  let made = List.concat_map (fun (maker : Shape.maker) -> List.map (fun (_, file) -> at t.places.home file) maker.makes) (makers t) in
  List.iter (fun file -> remove (there t file); if Sys.file_exists (of_dune t file) then link (of_dune t file) (there t file)) made;
  Hashtbl.reset t.making;
  Hashtbl.reset t.not_made;
  Work.settle t.work;
  Hashtbl.reset t.signatures;
  sync t;
  Hashtbl.reset t.touched;
  compared
