type places = { root : string; home : string; dune : string; own : string; rules : string; fennec : string }

type recipes = { recipe : Recipe.t; folders : string list }
type change = string * string option

type task = Work.job
type pool = (string * task) Pool.t
(* What the commands of two files have in common: the library, the extension, and whether the module has an interface. *)
type kind = string * string * bool
type step = { words : string list; output : string option; settings : (string * string) list; is_done : unit -> bool (* by the one before it *) }

let step ?output ?(settings = []) ?(is_done = Fun.const false) words = { words; output; settings; is_done }
(* What a compiler has made: the interface, the code, and what there is to know of them. *)
type outcome = { interface : string; code : string; about : Readers.about }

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
  kept : (string, outcome) Hashtbl.t; (* by their keys *)
  kept_since : string Queue.t;
  prepared : (string, unit) Hashtbl.t; (* what the compiler is given, where it is not dune's of today *)
  stale : (string, unit) Hashtbl.t; (* sources that say something else than what the compiler would be given *)
  named : (string, unit) Hashtbl.t; (* those that ocamldep was asked about here: of the others it is known since dune has made them *)
  names : Names.t;
  interfaces : (Modules.id, string) Hashtbl.t; (* what the interface that is there was compiled from, and with *)
  making : (string, unit) Hashtbl.t; (* makers that have to run, by their mode *)
  not_made : (string, string) Hashtbl.t; (* what is wrong, by the mode of the maker *)
  touched : (string, unit) Hashtbl.t; (* compiled files that are, or were, others than dune had when it was asked last *)
  imports : (Modules.id, Imports.t) Hashtbl.t; (* those of the interfaces that are there, as far as somebody asked *)
  others_now : (string, Modules.id) Hashtbl.t; (* interfaces that have become others since this began, by the names in those lists. What was kept of a module can go back to the ones from before, also long after dune has built *)
  others_in : (Modules.id, string list) Hashtbl.t; (* the names that have come or gone in a folder since its module was compiled *)
  behind : (Modules.id, unit) Hashtbl.t; (* those that go back to one of these and do not say so yet: whoever is about to be read is renewed first *)
  abouts : (Modules.id, Readers.about) Hashtbl.t; (* of the interfaces that are there, as far as somebody asked *)
  asked : (Modules.id, unit Lazy.t) Hashtbl.t; (* those that the compiler is being asked about *)
  faces : (Modules.id, string) Hashtbl.t; (* what they were when this began *)
  compiling : (int, Modules.id) Hashtbl.t; (* jobs whose compiler runs, by their turns *)
  disturbed : (int, unit) Hashtbl.t; (* jobs during which something has changed that they go back to: they may have read one interface from before and one from after that *)
  mutable made : Modules.id list;
  took : (Modules.id, float) Hashtbl.t; (* seconds that a compiler needed for it last *)
  interfaces_begun : (int, string) Hashtbl.t; (* the same of a job that runs, by its turn *)
  began : (int, float) Hashtbl.t; (* when a job's compiler was started, by its turn *)
  apart : (Modules.id, unit) Hashtbl.t; (* those whose code is still where it was made *)
  never : (Modules.id, [ `Later | `The_start ]) Hashtbl.t; (* those that were not compiled yet, so that nobody can have read them *)
  seen : (string, float * int) Hashtbl.t; (* dune's files as they were looked at last *)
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

(* The same but for some bytes: when the file is ours, and not one of dune's, these alone are written, which is eight times faster. Somebody who reads it at this moment is told that it has changed. *)
let correct file ~was ~now =
  let is_ours = String.length was = String.length now && (match Unix.stat file with { st_nlink; st_perm; _ } -> st_nlink = 1 && st_perm land 0o200 <> 0 | exception Unix.Unix_error _ -> false) in
  if not is_ours then write file now
  else begin
    let out = Unix.openfile file [ O_WRONLY; O_CLOEXEC ] 0 in
    Fun.protect ~finally:(fun () -> Unix.close out) @@ fun () ->
    let length = String.length now in
    let rec next at = if at < length then if String.unsafe_get was at = String.unsafe_get now at then next (at + 1) else one at (at + 1) at
    (* bytes that are the same by chance do not end it *)
    and one from at last =
      if at < length && at - last < 16 then one from (at + 1) (if String.unsafe_get was at = String.unsafe_get now at then last else at)
      else begin
        ignore (Unix.lseek out from SEEK_SET);
        ignore (Unix.write_substring out now from (last + 1 - from));
        next at
      end
    in
    next 0
  end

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
  Array.iter (fun file -> if is_compiled file && is_new t (of_dune t (objects / file)) then link (of_dune t (objects / file)) (there t (objects / file))) (names_in (of_dune t objects))

(* ---- the folders of a side ---- *)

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

(* Those of the app itself, and the packages. OCaml's own stay apart, for a package's module of the same name counts more than one of those. *)
let folders t number (recipe : Recipe.t) =
  let own, others = List.partition (fun folder -> List.mem folder t.libraries) recipe.visible in
  let whole folder = if Filename.is_relative folder then of_dune t folder else folder in
  let name what = Printf.sprintf ".libraries/%s%d" what number in
  List.concat_map (fun folder -> [ "-I"; folder ]) own
  @ [ "-I"; one_folder t (name "visible") (List.map whole others) ]
  @ if recipe.hidden = [] then [] else [ "-H"; one_folder t (name "hidden") (List.map whole recipe.hidden) ]

let key (about : Modules.about) file : kind = (about.objects, Filename.extension file, about.interface <> None)
let sources (about : Modules.about) = about.source :: Option.to_list about.interface

let makers t = if t.libraries = [] then [] else List.filter (fun (maker : Shape.maker) -> maker.on = t.context) Shape.makers

(* dune has a copy of each source, which is linked: a save is compared with it, and a stylesheet names others *)
let mirror ?(is_built = true) t =
  let rec below path =
    let from = t.places.root / path in
    match Sys.is_directory from with
    | true -> Array.iter (fun name -> if name.[0] <> '.' then below (path / name)) (names_in from)
    | false ->
      make_folder (Filename.dirname (there t path));
      if is_built && Sys.file_exists (of_dune t path) then link (of_dune t path) (there t path) else write (there t path) (read from)
    | exception Sys_error _ -> ()
  in
  List.iter (fun name -> below (at t.places.home name)) ("server.ml" :: Picture.looked_at)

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

let put_new t about ~since = let id = Modules.put t.modules about in Hashtbl.replace t.never id since; Work.changed t.work id

(* what is new in a file that is one module's; [true] when a module has come or gone *)
let of_module ?(since = `Later) t file text =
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
      List.iter (fun table -> Hashtbl.remove table id) [ t.interfaces; t.faces ];
      Hashtbl.remove t.behind id;
      Hashtbl.remove t.never id;
      Hashtbl.remove t.imports id;
      Hashtbl.remove t.abouts id;
      Hashtbl.remove t.others_now (String.capitalize_ascii its.name);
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
    | None, Some _ -> put_new t about ~since; true)
  | _ -> false

let text_of_folder t (its : Modules.about) = Shape.folder_text { its with objects = Option.get (in_app t.places.home its.objects) } (folder_modules t ~objects:its.objects its.within)

(* what was compiled last, or is at this moment *)
let folder_as_it_is t (its : Modules.about) =
  let file = Recipe.prepared its.source in
  match said t file with Some text -> Some text | None -> said_in (of_dune t file)

(* the modules of the folders around some that have come or gone *)
let around ?(since = `Later) t files =
  let abouts = List.filter (fun (about : Modules.about) -> List.mem about.objects t.libraries) (List.filter_map (about_of t.places.home) files) in
  let folders = List.sort_uniq compare (List.concat_map (fun (about : Modules.about) -> List.map (fun within -> (about.objects, within)) (folders_of about)) abouts) in
  let one (objects, within) =
    let its = folder t ~objects within in
    match (folder_modules t ~objects within, Modules.find t.modules ~objects:its.objects ~name:its.name) with
    | [], None -> ()
    | [], Some id -> Work.gone t.work id
    | _, None -> put_new t its ~since
    (* nobody in it has come or gone, but further in *)
    | _, Some _ when folder_as_it_is t its = Some (text_of_folder t its) -> ()
    | _, Some _ -> Work.changed t.work (Modules.put t.modules its)
  in
  (* the innermost first: whether it is there is what the one around it says *)
  List.iter one (List.rev folders)

let put_text t file text =
  let before = said t file in
  if before <> text then begin
    Hashtbl.replace t.stale file ();
    (match text with Some text -> write (there t file) text | None -> remove (there t file));
    if of_module t file text then around t [ file ];
    let of_app = Option.get (in_app t.places.home file) in
    List.iter (fun (maker : Shape.maker) -> if maker.reads before of_app <> maker.reads text of_app then begin
          if maker.mode <> "styles" && maker.mode <> "unseen" then t.is_renamed <- true;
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

let in_order t ~objects = Program.in_order t.modules ~says:(names_in_source t) ~objects

let prepare t (job : Work.job) (about : Modules.about) =
  let steps file =
    let { recipe; folders } = recipe t about file in
    let prepared = there t (Recipe.prepared file) in
    let before = if about.is_folder then folder_as_it_is t about else None in
    Hashtbl.replace t.prepared (Recipe.prepared file) ();
    remove prepared;
    let fill words = fill about file folders words in
    let compiler = match recipe.compile with Word program :: _ -> program | _ -> "ocamlc" in
    match recipe.ppx with
    (* the interface of a program, which dune writes: it has nothing in it *)
    | None when not about.is_folder -> fetch t file; []
    | None ->
      let now = text_of_folder t about in
      Option.iter (fun before -> Hashtbl.replace t.others_in job.id (Shape.others_in ~before ~now @ Option.value (Hashtbl.find_opt t.others_in job.id) ~default:[])) before;
      write prepared now;
      []
    | Some ppx ->
      Option.fold ~none:[] ~some:(fun pre -> let made = there t (Option.get (Recipe.made file)) in remove made; [ step (fill pre) ~output:made ]) recipe.pre
      @
      let names = names_file t file in
      remove names;
      [ step (fill ppx) ~settings:[ (Standing.names, names) ];
        step [ ocamldep_beside compiler; "-modules"; (if is_interface file then "-intf" else "-impl"); Recipe.prepared file ] ~output:names ~is_done:(fun () -> Sys.file_exists names) ]
  in
  let files = if about.is_folder then sources about else List.filter (Hashtbl.mem t.stale) (sources about) in
  Hashtbl.replace t.steps job.turn (List.concat_map steps files)

let says text part =
  let rec from at = at + String.length part <= String.length text && (String.sub text at (String.length part) = part || from (at + 1)) in
  from 0

let interface_of t about = in_place t about ".cmi"
let unit_name (about : Modules.about) = String.capitalize_ascii about.name

(* all that a compiler of this one can come to read *)
let each_need t id f = List.iter f (Modules.all_needs t.modules id)

(* all who go back to this one *)
let users t id = List.filter (fun other -> not (Modules.about t.modules other).is_folder) (Modules.all_users t.modules id)

(* ---- what others have to know of a module ---- *)

let imports_of t id =
  match Hashtbl.find_opt t.imports id with
  | Some _ as known -> known
  | None -> (
    match Imports.of_interface (read (interface_of t (Modules.about t.modules id))) with
    | imports -> Hashtbl.replace t.imports id imports; Some imports
    | exception (Sys_error _ | Failure _) -> None)

let renew t ~of_ ~into file =
  match read file with
  | exception Sys_error _ -> None
  | text ->
    let before = of_ text in
    let of_now id = if Modules.is_there t.modules id then imports_of t id else None in
    let now = Imports.renewed before ~now:(fun name -> Option.bind (Hashtbl.find_opt t.others_now name) of_now) in
    if now <> before then correct file ~was:text ~now:(into text now);
    Some (now, now <> before)

let renew_interface t id =
  if Hashtbl.mem t.behind id then
    let about = Modules.about t.modules id in
    Option.iter (fun (now, _) -> Hashtbl.replace t.imports id now) (renew t ~of_:Imports.of_interface ~into:Imports.in_interface (interface_of t about))

(* All of it, once nothing is compiled any more: the server is another one when one of its modules says that it goes back to another one. *)
let renew_all t =
  let one id () =
    if Modules.is_there t.modules id then begin
      renew_interface t id;
      match renew t ~of_:Imports.of_code ~into:Imports.in_code (in_place t (Modules.about t.modules id) ".cmo") with
      | Some (_, true) -> touch t (Modules.about t.modules id); if not (List.mem id t.made) then t.made <- id :: t.made
      | _ -> ()
    end
  in
  Hashtbl.iter one t.behind;
  Hashtbl.reset t.behind

(* The digest of an interface stands in front of what it was compiled with. It is all there is to know when the compiler does not tell more. *)
let known_by imports = Readers.unknown (match imports with (_, Some digest) :: _ -> Digest.to_hex digest | _ -> "none")

let learn t id about =
  Hashtbl.replace t.abouts id about;
  if not (Hashtbl.mem t.faces id) then Hashtbl.replace t.faces id about.Readers.face

let compiler_of t = Hashtbl.fold (fun _ { recipe; _ } found -> match recipe.Recipe.compile with Word program :: _ -> program | _ -> found) t.recipes "ocamlc"

(* It is asked about many at once, and tells while others compile. *)
let ask_about t ids =
  match List.filter (fun id -> not (Hashtbl.mem t.abouts id || Hashtbl.mem t.asked id)) ids with
  | [] -> ()
  | ids ->
    let files = List.map (fun id -> interface_of t (Modules.about t.modules id)) ids in
    let answer = Pool.ask t.pool ~folder:(t.places.own / t.context) (compiler_of t :: "-about" :: files) in
    let take = lazy (
      let abouts = Option.fold ~none:[] ~some:Readers.of_text (answer ()) in
      let unknown id = known_by (Option.value (imports_of t id) ~default:[]) in
      let rec each ids abouts =
        match ids with
        | [] -> ()
        | id :: ids ->
          let about, abouts = match abouts with about :: abouts -> ((if about.Readers.face = "" then None else Some about), abouts) | [] -> (None, []) in
          Hashtbl.remove t.asked id;
          (* it can have been compiled since *)
          if Modules.is_there t.modules id && not (Hashtbl.mem t.abouts id) then learn t id (match about with Some about -> about | None -> unknown id);
          each ids abouts
      in
      each ids abouts)
    in
    List.iter (fun id -> Hashtbl.replace t.asked id take) ids

let about_of_id t id =
  ask_about t [ id ];
  Option.iter Lazy.force (Hashtbl.find_opt t.asked id);
  Hashtbl.find t.abouts id

(* what a module is to those that read it, in few letters: nothing at all for one that means what it did when this began *)
let face t id = match (Hashtbl.find_opt t.abouts id, Hashtbl.find_opt t.faces id) with Some { face; _ }, first when first <> Some face -> face | _ -> ""

let compile t (job : Work.job) (about : Modules.about) =
  bring t job.id;
  List.iter (fetch t) (sources about);
  let of_source file = Digest.to_hex (Digest.file (there t (Recipe.prepared file))) in
  (* Whom it goes back to depends on what those name that it reads *)
  let reads ids =
    let all = Hashtbl.create 64 in
    let add id = Hashtbl.replace all id () in
    List.iter (fun id -> add id; each_need t id add) ids;
    List.sort compare (Hashtbl.fold (fun id () all -> id :: all) all []) |> List.map (fun id -> String.concat " " [ string_of_int id; face t id; Modules.names_digest t.modules id ])
  in
  let interface = Option.map (fun file -> Digest.to_hex (Digest.string (String.concat "\n" (of_source file :: reads (Modules.meaning t.modules job.id (names_in_source t file)))))) about.interface in
  Hashtbl.replace t.keys job.turn (Digest.to_hex (Digest.string (String.concat "\n" ((about.objects :: about.name :: List.map of_source (sources about)) @ reads (Modules.needs t.modules job.id)))));
  (* what the others were compiled with *)
  ignore (imports_of t job.id);
  if Sys.file_exists (interface_of t about) then begin
    ask_about t [ job.id ];
    (* these will be asked about if it means something else then, and they are many *)
    ask_about t (users t job.id)
  end;
  (* The others see it when it is done. A folder's module says in which folder it was made, so it is made in its place; it is nobody's until then. *)
  let objects = if about.is_folder then about.objects else apart about.objects in
  if about.is_folder then touch t about;
  let one file = let { recipe; folders } = recipe t about file in step (fill about file folders ~objects recipe.compile) in
  (* the interface first: the compiler looks for it beside what it makes. It is there already when neither it nor what it names is another one *)
  let is_there = interface <> None && Hashtbl.find_opt t.interfaces job.id = interface in
  remove (made_apart t about ".about");
  if is_there then (renew_interface t job.id; link (interface_of t about) (made_apart t about ".cmi"));
  Hashtbl.remove t.interfaces job.id;
  Option.iter (Hashtbl.replace t.interfaces_begun job.turn) interface;
  Hashtbl.replace t.steps job.turn (List.map one (if is_there then [ about.source ] else List.rev (sources about)));
  if about.is_folder then begin
    Option.iter Lazy.force (Hashtbl.find_opt t.asked job.id);
    (* there it can be a link to dune's *)
    List.iter (fun ending -> remove (in_place t about ending)) [ ".cmi"; ".cmo"; ".about" ]
  end

let forget t (job : Work.job) = Hashtbl.remove t.disturbed job.turn; Hashtbl.remove t.compiling job.turn; Hashtbl.remove t.steps job.turn; Hashtbl.remove t.keys job.turn; Hashtbl.remove t.began job.turn; Hashtbl.remove t.interfaces_begun job.turn

(* Those that have to be compiled again now that this one is made. All others that go back to it are only behind. *)
let readers t id ~before (about : Readers.about) =
  let now = Hashtbl.find t.imports id in
  match (before, Hashtbl.find_opt t.never id) with
  | Some (imports, _), _ when imports = now -> []
  (* whoever needs it waits for it *)
  | None, Some `The_start -> []
  | _ ->
    Hashtbl.replace t.others_now (unit_name (Modules.about t.modules id)) id;
    let users = List.filter (fun user -> not (Hashtbl.mem t.never user)) (users t id) in
    List.iter (fun user -> Hashtbl.replace t.behind user ()) users;
    let is_user = Hashtbl.create 64 in
    List.iter (fun user -> Hashtbl.replace is_user user ()) users;
    Hashtbl.iter (fun turn user -> if Hashtbl.mem is_user user then Hashtbl.replace t.disturbed turn ()) t.compiling;
    let means_another = match before with Some (imports, (its : Readers.about)) -> its.face <> about.face || Imports.has_lost ~before:imports ~now | None -> true in
    if means_another then ask_about t users;
    let has_error = List.filter (Hashtbl.mem is_user) (List.map fst (Work.wrong t.work)) in
    let others = Hashtbl.find_opt t.others_in id in
    Hashtbl.remove t.others_in id;
    has_error @ Readers.who t.modules ~about:(about_of_id t) ~users ~means_another ?others id

(* A finished module goes where the others find it: from where it was made, or [again] as it was kept. A folder's is there already. *)
let finish_compile t (job : Work.job) (about : Modules.about) ?(again = false) { interface; code; about = its } =
  touch t about;
  let place = in_place t about in
  let before = Option.map (fun imports -> (imports, about_of_id t job.id)) (Hashtbl.find_opt t.imports job.id) in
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
  Option.iter (Hashtbl.replace t.interfaces job.id) (Hashtbl.find_opt t.interfaces_begun job.turn);
  Hashtbl.replace t.imports job.id (Imports.of_interface interface);
  learn t job.id its;
  (* it was compiled with what was there when it began *)
  if Hashtbl.length t.others_now > 0 then Hashtbl.replace t.behind job.id ();
  forget t job;
  let readers = readers t job.id ~before its in
  Hashtbl.remove t.never job.id;
  Work.compiled t.work job (Ok readers)

let finish_prepare t (job : Work.job) (about : Modules.about) =
  forget t job;
  let done_ file = if Hashtbl.mem t.stale file then (Hashtbl.remove t.stale file; Hashtbl.replace t.named file ()) in
  List.iter done_ (sources about);
  Work.prepared t.work job (Ok (if about.is_folder then [] else List.concat_map (names_in_source t) (sources about)))

(* the next program of a job, or its end *)
let rec go_on t (job : Work.job) about =
  match (Hashtbl.find_opt t.steps job.turn, job.what) with
  | Some ({ is_done; _ } :: rest), _ when is_done () -> Hashtbl.replace t.steps job.turn rest; go_on t job about
  | Some ({ words; output; settings; _ } :: _), what ->
    if what = Compile then begin
      if Hashtbl.length t.behind > 0 then each_need t job.id (renew_interface t);
      (* the interface of this one is made already, and what it goes back to can have become another one since *)
      if Hashtbl.mem t.compiling job.turn then ignore (renew t ~of_:Imports.of_interface ~into:Imports.in_interface (made_apart t about ".cmi"));
      Hashtbl.replace t.compiling job.turn job.id;
      if not (Hashtbl.mem t.began job.turn) then Hashtbl.replace t.began job.turn (Unix.gettimeofday ())
    end;
    Pool.start t.pool (t.context, job) ~folder:(t.places.own / t.context) ~settings:(settings @ t.settings) ?output words
  | _, Prepare -> finish_prepare t job about
  | _, Compile ->
    let made = if about.is_folder then in_place t about else made_apart t about in
    let interface = read (made ".cmi") in
    let its = match Readers.of_text (read (made ".about")) with its :: _ -> its | [] | (exception Sys_error _) -> known_by (Imports.of_interface interface) in
    let outcome = { interface; code = read (made ".cmo"); about = its } in
    Option.iter (fun since -> Hashtbl.replace t.took job.id (Unix.gettimeofday () -. since)) (Hashtbl.find_opt t.began job.turn);
    (* what it has taken over from others is not in its key *)
    if its.takes = [] then Option.iter (fun key -> keep t key outcome) (Hashtbl.find_opt t.keys job.turn);
    (* that it takes over something of one that has become another one meanwhile, nobody knew *)
    if its.takes <> [] && Hashtbl.mem t.disturbed job.turn then (forget t job; Work.once_more t.work job) else finish_compile t job about outcome

let heard t (job : Work.job) (ending : Pool.ending) =
  if ending.ok && String.trim ending.said <> "" then Hashtbl.replace t.accepted (Modules.about t.modules job.id).source ending.said;
  if Work.is_wanted t.work job then begin
    let about = Modules.about t.modules job.id in
    match (Hashtbl.find_opt t.steps job.turn, job.what) with
    | Some (_ :: rest), _ when ending.ok -> Hashtbl.replace t.steps job.turn rest; go_on t job about
    | _, Prepare -> forget t job; Work.prepared t.work job (Error ending.said)
    | _, Compile when Hashtbl.mem t.disturbed job.turn && says ending.said "inconsistent assumptions" -> forget t job; Work.once_more t.work job
    | _, Compile -> forget t job; Work.compiled t.work job (Error ending.said)
  end
  else forget t job

(* ---- what is made of the whole app ---- *)

let take_over ?since t goes_to text =
  let file = at t.places.home goes_to in
  let before = match said t file with Some text -> Some text | None -> if since = None then said_in (of_dune t file) else None in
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
    else if goes_to = Fennec_layout.Reached.file then begin
      write (there t file) text;
      let others = List.map (at t.places.home) (Fennec_layout.Reached.changed ~before:(Option.value before ~default:"") ~now:text) in
      let is_concerned id = List.exists (fun file -> List.mem file others) (sources (Modules.about t.modules id)) in
      if others <> [] then List.iter (fun id -> List.iter (fun file -> Hashtbl.replace t.stale file ()) (sources (Modules.about t.modules id)); Work.changed t.work id) (List.filter is_concerned (Modules.all t.modules))
    end
    else (Hashtbl.replace t.stale file (); write (there t file) text; if of_module ?since t file (Some text) then around ?since t [ file ])

let make ?since t =
  let one (maker : Shape.maker) =
    if Hashtbl.mem t.making maker.mode then begin
      Hashtbl.remove t.making maker.mode;
      match maker.make t.picture with
      | made -> Hashtbl.remove t.not_made maker.mode; List.iter (fun (file, text) -> take_over ?since t (maker.goes_to file) text) made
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
  if Work.is_done t.work then (bring_all t; renew_all t)

let is_done t = Work.is_done t.work && Hashtbl.length t.making = 0

let wrong t =
  Hashtbl.fold (fun _ said all -> { file = at t.places.home "web"; said } :: all) t.not_made []
  @ List.map (fun (id, said) -> { file = (Modules.about t.modules id).source; said }) (Work.wrong t.work)

let made t = let made = List.filter (Modules.is_there t.modules) t.made in t.made <- []; List.rev_map (Modules.about t.modules) made
let warned t = let all = Hashtbl.fold (fun file said all -> { file; said } :: all) t.accepted [] in Hashtbl.reset t.accepted; List.sort compare all
let modules t = t.modules
let libraries t = t.libraries
let steps t = let all = List.length (Modules.all t.modules) in (all - Hashtbl.length t.never, all)
let is_renamed t = let is = t.is_renamed in t.is_renamed <- false; is
let compiled t about = in_place t about ".cmo"

(* ---- to begin with ---- *)

(* Nothing of the app is built: it is a save of all its files, for an app that had none. What dune has made for it is there already. *)
let from_the_start t =
  let is_there file = Sys.file_exists (there t file) in
  mirror t ~is_built:false;
  let ready = List.filter (fun file -> Sys.file_exists (of_dune t (Recipe.prepared file))) (List.map (at t.places.home) Shape.made_by_dune) in
  let files = List.filter is_there (List.map (at t.places.home) ("server.ml" :: Picture.files t.picture)) in
  Names.learn t.names ~ocamldep:(Lazy.force t.ocamldep) ~folder:(of_dune t "") (List.map Recipe.prepared ready);
  List.iter (fun file -> Hashtbl.replace t.stale file ()) files;
  (* an interface is one of a module that is there *)
  let interfaces, modules = List.partition is_interface (files @ ready) in
  List.iter (fun file -> ignore (of_module t file (Some "") ~since:`The_start)) (modules @ interfaces);
  List.iter (fun (maker : Shape.maker) -> Hashtbl.replace t.making maker.mode ()) (makers t);
  make t ~since:`The_start;
  around t (files @ ready @ List.map (at t.places.home) Shape.made) ~since:`The_start

(* Of each kind of module the shortest, for dune looks into all that this one needs before it says how it is compiled. So everything can be asked at once, before anything is known: each question
   by itself makes dune look at the whole app. What is not asked for here is asked for later. *)
let questions picture ~root ~home =
  let files = "server.ml" :: Shape.made @ Shape.made_by_dune @ Picture.files picture in
  let there = Hashtbl.create 256 in
  List.iter (fun file -> Hashtbl.replace there file ()) files;
  let shortest = Hashtbl.create 16 in
  let one file =
    match Shape.place file with
    | None -> ()
    | Some about ->
      let ask kind length source name = match Hashtbl.find_opt shortest kind with Some (before, _, _) when before <= length -> () | _ -> Hashtbl.replace shortest kind (length, source, name) in
      let length = try (Unix.stat (root / at home file)).st_size with Unix.Unix_error _ -> max_int in
      ask (about.objects, Filename.extension file, Hashtbl.mem there (Filename.remove_extension file ^ ".mli")) length file about.name;
      match about.within with [] -> () | whole :: _ -> let folder = Shape.folder ~objects:about.objects [ whole ] in ask (about.objects, ".ml-gen", false) 0 folder.source folder.name
  in
  List.iter one files;
  Hashtbl.fold (fun (objects, _, _) (_, source, name) all -> Recipe.questions ~source:(at home source) ~objects:(at home objects) ~name @ all) shortest []

let has_files picture objects = List.exists (fun file -> match Shape.place file with Some about -> about.objects = objects | None -> false) ("server.ml" :: Shape.made @ Picture.files picture)

(* The list has signs of its own, and a folder can have any name *)
let in_prefix_map path =
  let one = function '%' -> "%#" | '=' -> "%+" | ':' -> "%." | sign -> String.make 1 sign in
  String.concat "" (List.map one (List.of_seq (String.to_seq path)))

let%test "a folder of any name" = in_prefix_map "/my foxes 100%?/a:b=c" = "/my foxes 100%#?/a%.b%+c"

let create places ~picture ~context ~is_there ~is_built ~known ~ask ~pool =
  let modules = Modules.create () in
  let own = places.own / context in
  let table () = Hashtbl.create 64 in
  let took = Hashtbl.create 64 in
  (* the routes name all pages, which nobody knows before they are compiled once *)
  let takes id = match Hashtbl.find_opt took id with Some seconds -> seconds | None -> 0.02 +. (0.0002 *. float (List.length (Modules.needs modules id))) in
  (* dune names the folder it builds in like this, so that nothing says where that was *)
  let is_made (library : Shape.library) = if is_built then Sys.file_exists (places.dune / context / at places.home library.objects) else has_files picture library.objects in
  let is_here (library : Shape.library) = is_there library.objects && ((not library.server_only) || context = "default") && is_made library in
  let libraries = List.filter_map (fun (library : Shape.library) -> if is_here library then Some (at places.home library.objects) else None) Shape.libraries in
  let settings = [ ("BUILD_PATH_PREFIX_MAP", "/workspace_root=" ^ in_prefix_map own); (Standing.not_listed, String.concat "\n" libraries) ] in
  let known = List.filter (fun (rule : Recipe.rule) -> rule.context = context) (Recipe.rules ~root:places.rules known) in
  (* dune takes the one in PATH, and [ocamldep] is beside it *)
  let ocamldep = lazy (match List.find_map (fun (rule : Recipe.rule) -> match rule.run with program :: _ when String.starts_with ~prefix:"ocamlc" (Filename.basename program) -> Some program | _ -> None) known with Some compiler -> ocamldep_beside compiler | None -> "ocamldep") in
  let t =
    { places; picture; context; pool; settings; ocamldep; names = Names.create (places.own / (context ^ ".names")); libraries; modules; work = Work.create ~takes modules; recipes = table (); steps = table (); keys = table (); kept = table (); kept_since = Queue.create (); prepared = table (); stale = table (); named = table (); interfaces = table (); making = table (); not_made = table (); imports = table (); others_now = table (); others_in = table (); behind = table (); abouts = table (); asked = table (); faces = table (); compiling = table (); disturbed = table (); apart = table (); took; began = table (); interfaces_begun = table (); touched = table (); never = table ();
      made = []; seen = table (); is_renamed = false; accepted = table () }
  in
  (* Of an earlier time: whatever is not there is taken from dune when it is needed. What is dune's still, and would be linked again below, stays. *)
  let stays folder path = is_built && ((is_compiled path && List.mem folder libraries) || Sys.file_exists (places.root / path)) && is_link ~of_:(of_dune t path) (own / path) in
  let rec clean folder =
    let one name =
      let path = if folder = "" then name else folder / name in
      match Unix.lstat (own / path) with
      | { st_kind = S_DIR; _ } -> clean path
      | { st_kind = S_REG; _ } -> if not (stays folder path) then remove (own / path)
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    Array.iter (fun name -> if name <> ".libraries" then one name) (names_in (own / folder))
  in
  clean "";
  List.iter (fun objects -> List.iter (fun folder -> make_folder (own / folder)) [ objects; apart objects ]) libraries;
  if is_built then (List.iter (take t) libraries; sync t) else from_the_start t;
  let all = List.map (Modules.about modules) (Modules.all modules) in
  if all = [] && List.exists (fun (library : Shape.library) -> is_there library.objects) Shape.libraries then failwith "dune has made no modules yet";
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
  (* dune looks into all that this one needs before it says how it is compiled, so the shortest one is asked about *)
  let length source = try (Unix.stat (own / source)).st_size with Unix.Unix_error _ -> max_int in
  let files = List.concat_map (fun about -> List.map (fun source -> (about, source)) (sources about)) all in
  let files = if is_built then files else List.map snd (List.sort (fun (a, _) (b, _) -> Int.compare a b) (List.map (fun (about, source) -> (length source, (about, source))) files)) in
  List.iter (fun (about, source) -> one about source) files;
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
  Hashtbl.iter (fun _ { recipe; _ } -> List.iter begin_ [ recipe.pre; recipe.ppx; Some recipe.compile ]) t.recipes;
  if is_built then mirror t;
  List.iter (fun file -> let path = at places.home file in if Sys.file_exists (of_dune t path) then link (of_dune t path) (there t path)) [ Fennec_layout.Facts.side_file; Shape.facts; Fennec_layout.Reached.file ];
  t

(* ---- dune has the last word ---- *)

type verdict = Same | Same_meaning | Another

(* OCaml counts the names that it meets, in a folder's module too. So the interface of a page that was compiled before another page came has other numbers than with it, and another digest, which
   all have who go back to it. Of each pair, ours is the first. *)
let verdicts t pairs =
  let texts (ours, theirs) = match (read ours, read theirs) with texts -> Some texts | exception Sys_error _ -> None in
  let but_for_digests file (ours, theirs) =
    try (if Filename.extension file = ".cmi" then Imports.in_interface ours (Imports.of_interface theirs) else Imports.in_code ours (Imports.of_code theirs)) = theirs with Failure _ -> false
  in
  let first (file, pair) =
    match texts pair with
    | None -> (file, pair, Another)
    | Some (ours, theirs) -> (file, pair, if String.equal ours theirs then Same else if but_for_digests file (ours, theirs) then Same_meaning else Another)
  in
  let first = List.map first pairs in
  let asked = List.filter_map (fun (file, (ours, theirs), verdict) -> if verdict = Another && Filename.extension file = ".cmi" && Sys.file_exists ours then Some (file, [ ours; theirs ]) else None) first in
  let abouts = if asked = [] then [] else Option.fold ~none:[] ~some:Readers.of_text (Pool.ask t.pool ~folder:(t.places.own / t.context) (compiler_of t :: "-about" :: List.concat_map snd asked) ()) in
  let rec alike asked (abouts : Readers.about list) =
    match (asked, abouts) with
    | (file, _) :: asked, ours :: theirs :: abouts -> (if ours.face <> "" && ours.face = theirs.face then [ file ] else []) @ alike asked abouts
    | _ -> []
  in
  let alike = alike asked abouts in
  List.map (fun (file, _, verdict) -> (file, if verdict = Another && List.mem file alike then Same_meaning else verdict)) first

let agrees t ~missed =
  bring_all t;
  renew_all t;
  List.iter Hashtbl.reset [ t.stale; t.named ];
  Hashtbl.reset t.never;
  Hashtbl.reset t.others_in;
  Hashtbl.reset t.interfaces;
  let of_library objects =
    let looked file =
      let from = of_dune t (objects / file) and own = there t (objects / file) in
      if is_compiled file && (is_new t from || Hashtbl.mem t.touched (objects / file)) then Some (objects / file, (own, from)) else None
    in
    let there_too = names_in (of_dune t objects) in
    (* what is there only here is a mistake as well *)
    let too_much = List.filter (fun file -> is_compiled file && not (Array.mem file there_too)) (Array.to_list (names_in (there t objects))) in
    List.iter (fun file -> remove (there t (objects / file))) too_much;
    let compared = verdicts t (List.filter_map looked (Array.to_list there_too)) in
    List.iter (fun (file, verdict) -> if verdict <> Same then link (of_dune t file) (there t file)) compared;
    compared @ List.map (fun file -> (objects / file, Another)) too_much
  in
  let compared = List.concat_map of_library t.libraries in
  Hashtbl.reset t.imports;
  (* What was thought of a module is so if it was right. All that was made here goes back to what they were when this began. *)
  if List.exists (fun (_, verdict) -> verdict <> Same) compared then (Hashtbl.reset t.faces; Hashtbl.reset t.abouts; Hashtbl.reset t.kept; Queue.clear t.kept_since);
  (* most are links to what dune has made, and that is what it was *)
  let prepared = Hashtbl.fold (fun file () all -> file :: all) t.prepared [] in
  List.iter (fun file -> if stamp (there t file) <> stamp (of_dune t file) then (remove (there t file); Hashtbl.remove t.prepared file)) prepared;
  let is_there file = Sys.file_exists (t.places.root / file) in
  (* a text in private/ has no folder here yet: nobody asks for one until it is edited *)
  let link_dunes file = make_folder (Filename.dirname (there t file)); link (of_dune t file) (there t file) in
  List.iter (fun file -> remove (there t file); if is_there file then if Sys.file_exists (of_dune t file) then link_dunes file else write (there t file) (read (t.places.root / file))) missed;
  let made = if t.libraries = [] then [] else List.map (at t.places.home) Shape.made in
  List.iter (fun file -> remove (there t file); if Sys.file_exists (of_dune t file) then link_dunes file) made;
  Hashtbl.reset t.making;
  Hashtbl.reset t.not_made;
  Work.settle t.work;
  sync t;
  Hashtbl.reset t.touched;
  compared
