(* what dune runs, and where: its folder is one of the context *)
type command = { folder : string; run : string list }

type library = {
  objects : string;
  file : string; (* its script, as dune makes it *)
  command : command;
  mutable before : string; (* what the script begins with *)
  units : (string, Units.t) Hashtbl.t;
  mutable is_ours : bool; (* one of them was made here *)
}

(* A script that a page loads. Its text is on disk: that of a large app has megabytes, and there can be a hundred apps. *)
type page = {
  name : string;
  link : command;
  compile_entry : command;
  make_entry : command;
  mutable has : (string, unit) Hashtbl.t;
  mutable begins_with : string; (* the source of its last module, which starts it *)
  mutable entry : Units.t option; (* when it is made here *)
}

type job =
  | Archive of { of_ : string; turn : int } (* all modules of a library, by its folder of compiled ones *)
  | Library of { of_ : string; turn : int }
  | Script of { name : string; turn : int }
  | Compile_entry of { page : string; turn : int }
  | Make_entry of { page : string; turn : int }
  | Link of { page : string; turn : int } | Sheet of { page : string; turn : int }

type answer = { sources : string list; scripts : (string * string list option) list; sheets : string list; files : string list; wrong : Side.wrong list; ms : float }

type t = {
  places : Side.places;
  own : string; (* what is made here *)
  root : string;
  picture : Picture.t;
  browser : Side.t;
  libraries : library list;
  mutable order : int * string list list; (* the modules of each library as dune links them, at a version of [browser] *)
  pages : page list;
  pool : job Pool.t;
  settings : (string * string) list;
  waits : (job * string * string list) Queue.t; (* jobs for which there was no room *)
  mutable unmade : library list; (* those of which nothing is made yet, each before those that need it *)
  todo : (string, library * string) Hashtbl.t; (* modules to be made into scripts, with their .cmo *)
  compiled_from : (string, library * string) Hashtbl.t;
  restyle : (string, unit) Hashtbl.t;
  relink : (string, unit) Hashtbl.t;
  mutable is_wanted : bool; (* all modules are compiled for the first time *)
  mutable is_renamed : bool;
  running : (job, unit) Hashtbl.t;
  changed : (string, unit) Hashtbl.t; (* modules whose script says something else *)
  not_made : (string, Side.wrong) Hashtbl.t;
  made : (string, unit) Hashtbl.t; (* files of the web root that are not dune's *)
  seen : (string, float * int) Hashtbl.t;
  mutable sources : string list;
  mutable scripts : (string * string list option) list;
  mutable sheets : string list;
  mutable files : string list;
  mutable since : float option;
  mutable turn : int;
  mutable at_hand : (string * (float * int) * Units.page) list; (* the scripts that were looked into last, by their files *)
  mutable entries : string list; (* compiled, and to be made when the shapes of all others are known *)
}

let ( / ) = Filename.concat
let read file = In_channel.with_open_bin file In_channel.input_all
let context = "browser"
let at (places : Side.places) path = if places.home = "" then path else places.home / path
let of_dune (places : Side.places) path = places.dune / context / at places path
let run = "_web/run"

let islands = "fur_islands"

let script_of objects = Filename.dirname objects / "jsoo/default" / (fst (Program.library objects) ^ ".cma.js")
let names_in folder = try Sys.readdir folder with Sys_error _ -> [||]
let scripts_there places = List.filter_map (fun file -> Filename.chop_suffix_opt ~suffix:".bc.js" file) (List.sort compare (Array.to_list (names_in (of_dune places run))))

let libraries_for scripts ~is_there = if scripts = [] then [] else List.filter_map (fun (library : Shape.library) -> if (not library.server_only) && is_there library.objects then Some library.objects else None) Shape.libraries

let entry_module name = "dune__exe__" ^ String.capitalize_ascii name
let compiled_entry name = run / ("." ^ name ^ ".eobjs/byte") / (entry_module name ^ ".cmo")
let made_entry name = run / ("." ^ name ^ ".eobjs/jsoo") / (entry_module name ^ ".cmo.js")

let is_built places objects = Sys.file_exists (of_dune places (script_of objects))

let questions places ~scripts ~is_there =
  List.map (at places) (List.map script_of (libraries_for scripts ~is_there) @ List.concat_map (fun name -> [ run / (name ^ ".bc.js"); compiled_entry name; made_entry name ]) scripts)

(* The islands of an app can be all that a browser gets, and they name none of its pages: then no script is made of those. *)
let are_linked places ~scripts rules =
  let links (rule : Recipe.rule) = rule.context = context && List.exists (fun name -> List.mem (at places (run / (name ^ ".bc.js"))) rule.targets) scripts in
  let named (rule : Recipe.rule) = List.map (fun word -> Recipe.plain (rule.folder / word)) rule.run in
  let named = List.concat_map named (List.filter links (Recipe.rules ~root:places.rules rules)) in
  fun objects -> List.mem (at places (script_of objects)) named

let root t = t.root
let units_of t name =
  match List.find_map (fun library -> Hashtbl.find_opt library.units name) t.libraries with
  | Some unit -> Some unit
  | None -> List.find_map (fun page -> match page.entry with Some unit when unit.name = name -> Some unit | _ -> None) t.pages

let rec files_below folder path =
  let at = folder / path in
  match Sys.is_directory at with
  | true -> List.concat_map (fun name -> files_below folder (if path = "" then name else path / name)) (Array.to_list (names_in at))
  | false -> [ path ]
  | exception Sys_error _ -> []

let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)
let is_new t file = let now = stamp file in let known = Hashtbl.find_opt t.seen file = Some now in Hashtbl.replace t.seen file now; not known

(* dune's own file again. It never writes into one, so a link to it stays what it is *)
let take t file =
  let from = of_dune t.places ("webroot" / file) and own = t.root / file in
  if Sys.file_exists from then (Side.make_folder (Filename.dirname own); Side.link from own) else Side.remove own

let put t file text = Side.write (t.root / file) text; Hashtbl.replace t.made file ()
let script_file name = "_apps" / name / "main.js"

let take_units library script =
  let before, units = Units.read script in
  library.before <- before;
  Hashtbl.reset library.units;
  List.iter (fun (unit : Units.t) -> Hashtbl.replace library.units unit.name unit) units

let read_library t library =
  let file = of_dune t.places library.file in
  (* a save that was undone leaves dune with the file that it had *)
  if is_new t file || library.is_ours then take_units library (read file);
  library.is_ours <- false

let table_of names = let table = Hashtbl.create 64 in List.iter (fun name -> Hashtbl.replace table name ()) names; table

let read_page t page =
  let file = of_dune t.places (run / (page.name ^ ".bc.js")) in
  if is_new t file || page.entry <> None then page.has <- table_of (Units.names (Units.page (read file)));
  page.entry <- None;
  page.begins_with <- (try read (of_dune t.places (run / (page.name ^ ".ml"))) with Sys_error _ -> "")

(* The order of before, if it is another one now. It can be one although each module still finds before it what it needs: what a file names in its types alone counts for dune, and what it no longer names does too. *)
let reordered t =
  let version = Modules.version (Side.modules t.browser) and before = snd t.order in
  if version = fst t.order then None
  else begin
    let name id = String.capitalize_ascii (Modules.about (Side.modules t.browser) id).name in
    t.order <- (version, List.map (fun library -> List.map name (Side.in_order t.browser ~objects:(at t.places library.objects))) t.libraries);
    (* at first there was none *)
    if before = [] || snd t.order = before then None else Some before
  end

(* dune's web root instead of what is here: each file that was not already a link to it, and what [is_same] says of the two *)
let take_all t ~is_same =
  let from file = of_dune t.places ("webroot" / file) in
  let files = files_below (of_dune t.places "webroot") "" in
  let there = table_of files in
  let gone = List.filter (fun file -> not (Hashtbl.mem there file)) (files_below t.root "") in
  let news = List.filter (fun file -> is_new t (from file) || Hashtbl.mem t.made file) files in
  let compared = List.map (fun file -> (file, if is_same file (t.root / file) (from file) then Side.Same else Another)) (gone @ news) in
  List.iter (take t) (gone @ news);
  Hashtbl.reset t.made;
  List.iter (read_library t) t.libraries;
  List.iter (read_page t) t.pages;
  ignore (reordered t);
  compared

let shapes_file t = t.own / "shapes.js"
let write_shapes t = Side.write (shapes_file t) (Units.shapes (List.concat_map (fun library -> List.of_seq (Hashtbl.to_seq_values library.units)) t.libraries))

(* Dune has made no web root yet, but all that goes into it and is not made of the app's modules *)
let lay_out t =
  List.iter (fun file -> Side.remove (t.root / file)) (files_below t.root "");
  let made file =
    let link goes_to =
      let own = "_apps" / goes_to in
      Side.make_folder (Filename.dirname (t.root / own));
      Side.link (of_dune t.places (run / file)) (t.root / own);
      Hashtbl.replace t.made own ()
    in
    if not (Filename.check_suffix file ".bc.js") then Option.iter link (Fennec_plumbing.Bundles.goes_to file)
  in
  Array.iter made (names_in (of_dune t.places run));
  let public = t.places.root / at t.places "public" in
  List.iter (fun file -> put t file (read (public / file))) (files_below public "")

let create (places : Side.places) ~standing ~picture ~scripts ~is_built ~ask ~browser =
  let is_there objects = List.mem (at places objects) (Side.libraries browser) in
  let own = places.own / "served" / places.home in
  let rules = Recipe.rules ~root:places.rules (ask (questions places ~scripts ~is_there)) in
  let command target =
    match List.find_opt (fun (rule : Recipe.rule) -> rule.context = context && List.mem target rule.targets) rules with
    | Some rule -> { folder = rule.folder; run = rule.run }
    | None -> failwith ("dune has no rule for " ^ target)
  in
  let library objects = { objects; file = script_of objects; command = command (at places (script_of objects)); before = ""; units = Hashtbl.create 256; is_ours = false } in
  let page name = { name; link = command (at places (run / (name ^ ".bc.js"))); compile_entry = command (at places (compiled_entry name)); make_entry = command (at places (made_entry name)); has = Hashtbl.create 1; begins_with = ""; entry = None } in
  let table () = Hashtbl.create 16 in
  let t =
    { places; own; root = own / "webroot"; picture; browser; libraries = List.map library (libraries_for scripts ~is_there); order = (-1, []); pages = List.map page scripts; pool = Pool.create ~standing ~most:(max 2 (Domain.recommended_domain_count ())) (); settings = [ (Standing.not_listed, String.concat "\n" (Side.libraries browser)) ]; waits = Queue.create (); unmade = [];
      todo = table (); compiled_from = table (); restyle = table (); relink = table (); is_wanted = false; is_renamed = false; running = Hashtbl.create 16; changed = table (); not_made = table (); made = table (); seen = table (); sources = []; scripts = []; sheets = []; files = []; since = None; turn = 0; at_hand = []; entries = [] }
  in
  Side.make_folder t.root;
  (* one that was killed has left what it was at *)
  Array.iter (fun name -> Side.remove (own / "new" / name)) (names_in (own / "new"));
  if is_built then ignore (take_all t ~is_same:(fun _ _ _ -> true)) else (t.unmade <- t.libraries; lay_out t);
  write_shapes t;
  List.iter (fun library -> Pool.begin_ t.pool ~folder:t.own (List.hd library.command.run)) t.libraries;
  t

(* ---- the commands, as dune's rules have them ---- *)

let library_file t library = t.own / "libraries" / (fst (Program.library library.objects) ^ ".cma.js")
let entry_file t page ending = t.own / "entries" / page.name / (entry_module page.name ^ ending)

(* Where the file is that a command names: modules of the app are here, and all else is dune's *)
let compiled_here t = t.places.own / context
let own_folder t command path = let path = Recipe.plain (command.folder / path) in if List.exists (fun library -> at t.places library.objects = path) t.libraries then Some path else None
let whole t command path =
  if not (Filename.is_relative path) then path
  else match own_folder t command path with Some path -> compiled_here t / path | None -> t.places.dune / context / Recipe.plain (command.folder / path)

let library_named t command path = if Filename.is_relative path then List.find_opt (fun library -> at t.places library.file = Recipe.plain (command.folder / path)) t.libraries else None

(* The shapes of what is not the app's stay as they are. Those of its modules are in one file, that of today. *)
let rec with_shapes t command = function
  | "--load-shape" :: file :: rest -> if library_named t command file <> None then with_shapes t command rest else "--load-shape" :: whole t command file :: with_shapes t command rest
  | word :: rest -> word :: with_shapes t command rest
  | [] -> [ "--load-shape"; shapes_file t ]

(* a module is made as its library is, but for what goes in and where it goes *)
let script_command t command ~cmo ~into =
  let rec go = function
    | "-o" :: _ :: rest -> "-o" :: into :: go rest
    | "--load-shape" :: file :: rest -> "--load-shape" :: file :: go rest
    | word :: rest -> (if List.mem (Filename.extension word) [ ".cma"; ".cmo" ] then cmo else word) :: go rest
    | [] -> []
  in
  with_shapes t command (go command.run)

let link_command t page ~into =
  let rec go = function
    | "-o" :: _ :: rest -> "-o" :: into :: go rest
    | word :: rest when Filename.extension word = ".js" ->
      (match library_named t page.link word with
       | Some library -> library_file t library
       | None -> if page.entry <> None && Filename.basename word = Filename.basename (made_entry page.name) then entry_file t page ".js" else whole t page.link word)
      :: go rest
    | word :: rest -> word :: go rest
    | [] -> []
  in
  go page.link.run

let entry_command t page =
  let rec go = function
    | "-o" :: _ :: rest -> "-o" :: entry_file t page ".cmo" :: go rest
    | "-impl" :: _ :: rest -> "-impl" :: entry_file t page ".ml" :: go rest
    (* what stands by for the compiler takes whole paths for those of packages, which stay as they are *)
    | (("-I" | "-H") as flag) :: folder :: rest -> flag :: (match own_folder t page.compile_entry folder with Some own -> own | None -> whole t page.compile_entry folder) :: go rest
    (* its interface is empty, and nobody asks for it *)
    | "-cmi-file" :: _ :: rest | ("-bin-annot" | "-bin-annot-occurrences") :: rest -> go rest
    | word :: rest -> word :: go rest
    | [] -> []
  in
  go page.compile_entry.run

let units_in_order t = List.map2 (fun library names -> (library, List.filter_map (Hashtbl.find_opt library.units) names)) t.libraries (snd t.order)
let write_library t (library, units) = Side.write (library_file t library) (Units.archive (library.before, units))

(* ---- what a save changes ---- *)

let of_app t file = Side.in_app t.places.home file
let is_sheet file = List.mem (Filename.extension file) [ ".css"; ".scss" ]
let has_sheet t name = Sys.file_exists (of_dune t.places (run / (name ^ ".sheet.css")))
let apps t = List.filter_map (fun file -> Filename.chop_suffix_opt ~suffix:".sheet.css" file) (Array.to_list (names_in (of_dune t.places run)))

(* the app that a sheet belongs to. A new one of an app that had none is a new rule, and that is dune's *)
let sheets_of t file =
  match String.split_on_char '/' file with
  | "web" :: "apps" :: app :: _ :: _ -> if has_sheet t app then [ app ] else []
  | "web" :: _ -> apps t
  | _ -> []

let knows t file =
  match of_app t file with
  | None -> false
  | Some file -> (is_sheet file && Sys.file_exists (of_dune t.places file) && sheets_of t file <> []) || String.starts_with ~prefix:"public/" file

let begin_ t = if t.since = None then t.since <- Some (Unix.gettimeofday ())
let its_own file = String.sub file 7 (String.length file - 7)

let save t files =
  begin_ t;
  let one file =
    let own = Option.get (of_app t file) and text = match read (t.places.root / file) with text -> Some text | exception Sys_error _ -> None in
    if is_sheet own && not (String.starts_with ~prefix:"public/" own) then begin
      let mirrored = t.places.own / context / file in
      (match text with Some text -> Side.write mirrored text | None -> Side.remove mirrored);
      List.iter (fun app -> Hashtbl.replace t.restyle app ()) (sheets_of t own)
    end
    else begin
      let served = its_own own in
      t.files <- served :: t.files;
      match text with Some text -> put t served text | None -> Side.remove (t.root / served); Hashtbl.replace t.made served ()
    end
  in
  List.iter one files

let is_unmade t = t.unmade <> []

let compiled t files =
  if files <> [] && is_unmade t then (begin_ t; t.unmade <- t.libraries; t.is_wanted <- true)
  else if files <> [] then begin
    begin_ t;
    let of_cmo file =
      let name = Filename.remove_extension (Filename.basename file) and folder = Filename.dirname file in
      List.iter (fun library -> if String.ends_with ~suffix:("/" ^ at t.places library.objects) folder then Hashtbl.replace t.todo (String.capitalize_ascii name) (library, file)) t.libraries
    in
    List.iter of_cmo files
  end

(* ---- the work ---- *)

let is_running t job = Hashtbl.mem t.running job
let turn_of = function Archive { turn; _ } | Library { turn; _ } | Script { turn; _ } | Compile_entry { turn; _ } | Make_entry { turn; _ } | Link { turn; _ } | Sheet { turn; _ } -> turn
let new_file t job = t.own / "new" / (string_of_int (turn_of job) ^ ".js")

let begin_job t job ~folder words =
  Side.make_folder (t.own / "new");
  Hashtbl.replace t.running job ();
  Queue.push (job, folder, words) t.waits

(* there can be a hundred pages to link *)
let rec start_waiting t =
  if Pool.has_room t.pool then
    match Queue.take_opt t.waits with
    | Some (job, folder, words) -> if is_running t job then Pool.start t.pool job ~folder ~settings:t.settings words; start_waiting t
    | None -> ()

let next t = t.turn <- t.turn + 1; t.turn

let same_place a b =
  match (a, b) with
  | (Archive { of_ = a; _ } | Library { of_ = a; _ }), (Archive { of_ = b; _ } | Library { of_ = b; _ }) -> a = b
  | Script { name = a; _ }, Script { name = b; _ } | (Link { page = a; _ }, Link { page = b; _ }) | Sheet { page = a; _ }, Sheet { page = b; _ } -> a = b
  | (Compile_entry { page = a; _ } | Make_entry { page = a; _ }), (Compile_entry { page = b; _ } | Make_entry { page = b; _ }) -> a = b
  | _ -> false

(* what runs for the same is about something older *)
let instead t job =
  Pool.stop t.pool (same_place job);
  List.iter (fun other -> if same_place job other then (Hashtbl.remove t.running other; Side.remove (new_file t other))) (List.of_seq (Hashtbl.to_seq_keys t.running))

let wrong_with t key ~file (ending : Pool.ending) = Hashtbl.replace t.not_made key { Side.file; said = ending.said }

let heard_of_script t job name (ending : Pool.ending) =
  let library, cmo = Hashtbl.find t.compiled_from name in
  let file = new_file t job in
  if not ending.ok then wrong_with t name ~file:cmo ending
  else begin
    Hashtbl.remove t.not_made name;
    match Units.read (read file) with
    | _, [ unit ] ->
      let before = Hashtbl.find_opt library.units name in
      if before <> Some unit then begin
        Hashtbl.replace library.units name unit;
        library.is_ours <- true;
        Hashtbl.replace t.changed name ()
      end;
      (* whoever uses it was made for what it was like *)
      if Option.map (fun (unit : Units.t) -> unit.shape) before <> Some unit.shape then begin
        write_shapes t;
        let again user from = if not (Hashtbl.mem t.todo user) then Hashtbl.replace t.todo user from in
        let of_library library =
          let compiled user = t.places.own / context / at t.places library.objects / (String.uncapitalize_ascii user ^ ".cmo") in
          Hashtbl.iter (fun user (its : Units.t) -> if List.mem name its.needs then again user (library, compiled user)) library.units
        in
        List.iter of_library t.libraries;
        (* and who has only begun to use it: nothing is made of that yet, or it is being made *)
        let modules = Side.modules t.browser in
        let begun id = let user = String.capitalize_ascii (Modules.about modules id).name in Option.iter (again user) (Hashtbl.find_opt t.compiled_from user) in
        Option.iter (fun id -> List.iter begun (Modules.needed_by modules id)) (Modules.find modules ~objects:(at t.places library.objects) ~name)
      end
    | _ -> wrong_with t name ~file:cmo { ending with said = "js_of_ocaml has made no module of it" }
  end;
  Side.remove file

(* ---- a library of which nothing is made yet: all at once, as dune does it ---- *)

let archive_file t of_ = t.own / "libraries" / (fst (Program.library of_) ^ ".cma")
let compiler t = match t.pages with { compile_entry = { run = program :: _; _ }; _ } :: _ -> program | _ -> "ocamlc"

let start_library t =
  match t.unmade with
  | library :: _ when t.is_wanted ->
    t.is_wanted <- false;
    let modules = Side.modules t.browser in
    let ids = Side.in_order t.browser ~objects:(at t.places library.objects) in
    let files = List.map (fun id -> Side.compiled t.browser (Modules.about modules id)) ids in
    let job = Archive { of_ = library.objects; turn = next t } in
    let file = archive_file t library.objects in
    (* they are more than fit into a command *)
    Side.write (file ^ ".args") (String.concat "\n" files ^ "\n");
    List.iter (fun library -> instead t (Archive { of_ = library.objects; turn = 0 })) t.libraries;
    begin_job t job ~folder:t.own [ compiler t; "-a"; "-o"; file; "-args"; file ^ ".args" ]
  | _ -> ()

let heard_of_archive t of_ (ending : Pool.ending) =
  let library = List.find (fun library -> library.objects = of_) t.libraries in
  if not ending.ok then wrong_with t of_ ~file:"web" ending
  else begin
    let job = Library { of_; turn = next t } in
    begin_job t job ~folder:t.own (script_command t library.command ~cmo:(archive_file t of_) ~into:(new_file t job))
  end

let heard_of_library t job of_ (ending : Pool.ending) =
  let library = List.find (fun library -> library.objects = of_) t.libraries in
  if not ending.ok then wrong_with t of_ ~file:"web" ending
  else begin
    Hashtbl.remove t.not_made of_;
    take_units library (read (new_file t job));
    library.is_ours <- true;
    write_shapes t;
    t.unmade <- List.tl t.unmade;
    if t.unmade <> [] then t.is_wanted <- true
    else begin
      t.is_renamed <- true;
      List.iter (fun page -> Hashtbl.replace t.relink page.name ()) t.pages
    end
  end;
  Side.remove (new_file t job)

(* ---- the last module of a script, which says what routes there are ---- *)

let of_name t name = List.find (fun page -> page.name = name) t.pages

let start_entry t job ~folder words = instead t job; begin_job t job ~folder words

(* A large one takes milliseconds to be taken apart, and whoever works on a page saves it again. *)
let most_at_hand = 4

let keep_at_hand t file script = t.at_hand <- (file, stamp file, script) :: List.filteri (fun i _ -> i < most_at_hand - 1) (List.filter (fun (other, _, _) -> other <> file) t.at_hand)
let script_in t file = match List.find_opt (fun (other, was, _) -> other = file && was = stamp file) t.at_hand with Some (_, _, script) -> script | None -> Units.page (read file)

(* While its last module is compiled, its script can be taken apart: that takes as long as a small module. *)
let look_ahead t page =
  let file = t.root / script_file page.name in
  if Sys.file_exists file then keep_at_hand t file (script_in t file)

let start_entries t =
  if t.is_renamed then begin
    t.is_renamed <- false;
    let entries = Fennec_layout.Glue.entries (Picture.model t.picture) in
    let one page =
      match List.assoc_opt page.name entries with
      | Some text when text <> page.begins_with ->
        page.begins_with <- text;
        Side.write (entry_file t page ".ml") text;
        start_entry t (Compile_entry { page = page.name; turn = next t }) ~folder:(compiled_here t) (entry_command t page);
        true
      | _ -> false
    in
    let begun = List.filter one t.pages in
    if List.length begun <= most_at_hand then List.iter (look_ahead t) begun
  end

let heard_of_compiled_entry t name (ending : Pool.ending) =
  if not ending.ok then wrong_with t ("entry " ^ name) ~file:(at t.places ("web/apps/" ^ name)) ending else t.entries <- name :: t.entries

(* its script is made with what its pages are, so those of them that are made at this moment come first *)
let make_entries t =
  let is_script job () all = all || match job with Script _ -> true | _ -> false in
  if t.entries <> [] && Hashtbl.length t.todo = 0 && not (Hashtbl.fold is_script t.running false) then begin
    let one name =
      let page = of_name t name in
      start_entry t (Make_entry { page = name; turn = next t }) ~folder:t.own (script_command t page.make_entry ~cmo:(entry_file t page ".cmo") ~into:(entry_file t page ".js"))
    in
    List.iter one t.entries;
    t.entries <- []
  end

let heard_of_made_entry t name (ending : Pool.ending) =
  let page = of_name t name in
  if not ending.ok then wrong_with t ("entry " ^ name) ~file:(at t.places ("web/apps/" ^ name)) ending
  else begin
    Hashtbl.remove t.not_made ("entry " ^ name);
    match Units.read (read (entry_file t page ".js")) with
    | _, [ unit ] -> page.entry <- Some unit; Hashtbl.replace t.changed unit.name ()
    | _ -> ()
  end

let about t name =
  let modules = Side.modules t.browser in
  let find library = Modules.find modules ~objects:(at t.places library.objects) ~name:(String.uncapitalize_ascii name) in
  Option.map (Modules.about modules) (List.find_map find t.libraries)

let source_of t name = match about t name with Some about when not about.is_folder -> Some about.source | _ -> None

let is_entry name = String.starts_with ~prefix:"Dune__exe__" name

(* The script that a page has now, and its modules that have to run again: the changed ones, and those that use them, in the order of the page.
   Those are run in the page that is open. Only what draws can be run twice: a collection would be there two times. What it had not until now runs for the first time. *)
let again t page (script : Units.page) ~had =
  let concerned = Hashtbl.create 16 in
  let is_drawn name = match about t name with Some about -> about.is_folder || Filename.extension about.source = ".mlx" | None -> false in
  let one name =
    let its = units_of t name in
    let is_concerned = Hashtbl.mem t.changed name || Option.fold ~none:false ~some:(fun (unit : Units.t) -> List.exists (Hashtbl.mem concerned) unit.needs) its in
    if is_concerned then Hashtbl.replace concerned name ();
    if is_concerned || is_entry name || not (Hashtbl.mem had name) then Some name else None
  in
  let names = List.filter_map one (Units.names script) in
  if page.name <> islands && List.for_all (fun name -> is_entry name || is_drawn name || not (Hashtbl.mem had name)) names then Some (List.filter_map (Units.find script) names) else None

let is_gone t name = about t name = None && List.exists (fun library -> Hashtbl.mem library.units name) t.libraries

(* js_of_ocaml takes a quarter of a second for it *)
let linked t page script =
  let entry = match page.entry with Some entry -> Some entry | None -> (match Units.read (read (of_dune t.places (made_entry page.name))) with _, [ unit ] -> Some unit | _ -> None | exception Sys_error _ -> None) in
  Option.bind entry (fun entry -> Units.link_again script ~libraries:(List.map snd (units_in_order t)) ~is_gone:(is_gone t) ~entry)

let on_page t ~before page =
  let own = t.root / script_file page.name in
  let changed = List.filter_map (fun name -> if Hashtbl.mem page.has name then units_of t name else None) (List.of_seq (Hashtbl.to_seq_keys t.changed)) in
  let has order = List.map (List.filter (Hashtbl.mem page.has)) order in
  let is_reordered = Option.fold ~none:false ~some:(fun before -> has before <> has (snd t.order)) before in
  if changed <> [] || is_reordered then begin
    let script = script_in t own and is_first = not (List.mem_assoc page.name t.scripts) in
    let is_new_entry = List.exists (fun (unit : Units.t) -> is_entry unit.name) changed in
    match if (not is_reordered) && List.for_all (Units.put script) changed then Some script else linked t page script with
    | Some script ->
      let had = page.has in
      page.has <- table_of (Units.names script);
      t.scripts <- (page.name, if is_first && not is_new_entry then again t page script ~had else None) :: List.remove_assoc page.name t.scripts;
      put t (script_file page.name) (Units.script script);
      keep_at_hand t own script
    | None -> Hashtbl.replace t.relink page.name ()
  end

let heard_of_link t job name (ending : Pool.ending) =
  let page = of_name t name and file = new_file t job in
  if not ending.ok then wrong_with t ("link " ^ name) ~file:"web" ending
  else begin
    Hashtbl.remove t.not_made ("link " ^ name);
    let text = read file in
    page.has <- table_of (Units.names (Units.page text));
    t.scripts <- (name, None) :: List.remove_assoc name t.scripts;
    put t (script_file page.name) text
  end;
  Side.remove file

let sheet_of_folder t = t.places.own / context / at t.places run

let heard_of_sheet t name (ending : Pool.ending) =
  if not ending.ok then wrong_with t ("sheet " ^ name) ~file:(at t.places ("web/apps" / name)) ending
  else begin
    Hashtbl.remove t.not_made ("sheet " ^ name);
    let text = read (sheet_of_folder t / (name ^ ".css")) in
    let file = "_apps" / name / "main.css" in
    if (try read (t.root / file) with Sys_error _ -> "") <> text then (put t file text; t.sheets <- name :: List.filter (( <> ) name) t.sheets)
  end

let heard t (job, ending) =
  if is_running t job then begin
    Hashtbl.remove t.running job;
    match job with
    | Archive { of_; _ } -> heard_of_archive t of_ ending
    | Library { of_; _ } -> heard_of_library t job of_ ending
    | Script { name; _ } -> heard_of_script t job name ending | Link { page; _ } -> heard_of_link t job page ending | Sheet { page; _ } -> heard_of_sheet t page ending
    | Compile_entry { page; _ } -> heard_of_compiled_entry t page ending
    | Make_entry { page; _ } -> heard_of_made_entry t page ending
  end

let start_scripts t =
  let one (name, (library, cmo)) =
    if Pool.has_room t.pool then begin
      Hashtbl.remove t.todo name;
      Hashtbl.replace t.compiled_from name (library, cmo);
      let job = Script { name; turn = next t } in
      instead t job;
      begin_job t job ~folder:t.own (script_command t library.command ~cmo ~into:(new_file t job))
    end
  in
  List.iter one (List.of_seq (Hashtbl.to_seq t.todo))

let start_sheets t =
  let one name =
    if Pool.has_room t.pool then begin
      Hashtbl.remove t.restyle name;
      let job = Sheet { page = name; turn = next t } in
      instead t job;
      let sheet = name ^ ".sheet.css" and folder = sheet_of_folder t in
      Side.write (folder / sheet) (read (of_dune t.places (run / sheet)));
      begin_job t job ~folder [ t.places.fennec; "build"; "--out-name"; name ^ ".css"; "-o"; "."; sheet ]
    end
  in
  List.iter one (List.of_seq (Hashtbl.to_seq_keys t.restyle))

let start_links t =
  if Hashtbl.length t.relink > 0 then List.iter (write_library t) (units_in_order t);
  let one name =
    let page = of_name t name in
    let job = Link { page = name; turn = next t } in
    instead t job;
    begin_job t job ~folder:t.own (link_command t page ~into:(new_file t job))
  in
  List.iter one (List.of_seq (Hashtbl.to_seq_keys t.relink));
  Hashtbl.reset t.relink

let renamed t = begin_ t; t.is_renamed <- true

let waiting t = Pool.waiting t.pool
let close t = Pool.close t.pool
let is_working t = t.since <> None

let rec step t =
  List.iter (heard t) (Pool.ended t.pool);
  start_library t;
  start_scripts t;
  start_entries t;
  make_entries t;
  start_sheets t;
  start_waiting t;
  match t.since with
  | Some since when Hashtbl.length t.running = 0 && (not t.is_wanted) && Hashtbl.length t.todo = 0 && t.entries = [] && Hashtbl.length t.restyle = 0 ->
    let before = reordered t in
    if Hashtbl.length t.changed > 0 || Hashtbl.length t.relink > 0 || before <> None then begin
      List.iter (on_page t ~before) t.pages;
      t.sources <- List.filter_map (source_of t) (List.of_seq (Hashtbl.to_seq_keys t.changed)) @ t.sources;
      Hashtbl.reset t.changed;
      start_links t;
      step t
    end
    else begin
      let answer = { sources = List.sort_uniq compare t.sources; scripts = t.scripts; sheets = t.sheets; files = t.files; wrong = List.of_seq (Hashtbl.to_seq_values t.not_made); ms = (Unix.gettimeofday () -. since) *. 1000. } in
      t.since <- None;
      t.sources <- [];
      t.scripts <- [];
      t.sheets <- [];
      t.files <- [];
      Some answer
    end
  | _ -> None

(* ---- dune has the last word ---- *)

(* The same modules in the same order, saying the same: the lines between them tell where in a file one was. A module that nothing needs any more can still be
   in ours, for a page is not linked for that. *)
let is_same_script ours theirs =
  let ours = Units.page ours and theirs = Units.page theirs in
  let there = table_of (Units.names theirs) in
  let modules page = List.map (fun name -> (name, Units.find page name)) (Units.names page) in
  List.filter (fun (name, _) -> Hashtbl.mem there name) (modules ours) = modules theirs

let is_same file ours theirs =
  match (read ours, read theirs) with
  | ours, theirs -> String.equal ours theirs || (Filename.basename file = "main.js" && is_same_script ours theirs)
  | exception Sys_error _ -> not (Sys.file_exists ours || Sys.file_exists theirs)

let%test "a module that is left over is no difference, and everything else is one" =
  let script modules = String.concat "" (List.map (fun (name, text) -> Printf.sprintf "//# shape: %s:[]\n%s\n" name text) modules) in
  let is_same = is_same_script (script [ ("A", "a"); ("Gone", "g"); ("B", "b") ]) in
  is_same (script [ ("A", "a"); ("B", "b") ]) && not (List.exists (fun theirs -> is_same (script theirs)) [ [ ("A", "a"); ("B", "c") ]; [ ("B", "b"); ("A", "a") ]; [ ("A", "a"); ("B", "b"); ("C", "c") ] ])

let agrees t =
  Pool.stop t.pool (Fun.const true);
  List.iter (fun table -> Hashtbl.reset table) [ t.restyle; t.relink; t.changed ];
  Hashtbl.reset t.todo;
  Hashtbl.reset t.running;
  t.entries <- [];
  Queue.clear t.waits;
  t.unmade <- [];
  t.is_wanted <- false;
  Hashtbl.reset t.not_made;
  t.since <- None;
  let compared = take_all t ~is_same in
  write_shapes t;
  compared
