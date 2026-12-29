open Fennec_loop
open Fennec_forks
module Wire = Fennec_host.Dev_proto

type served = Nothing | Styles | Page | Patched | Server

type tested = { result : Test_run.result; ms : float }

type event =
  | Compiled of Warm.answer
  | Served of { what : served; wrong : Side.wrong list; ms : float }
  | Tested of tested option
  | Started of int
  | Line of string
  | Ended of Unix.process_status
  | Broken of string

(* tests that run *)
type run = { tests : Test_run.t; since : float }

(* What the pages are to have next. A server is started as soon as it can be, which is before their script is made. *)
type next = Shown | Undecided | Decided of { patch : string option }

type t = {
  places : Side.places;
  warm : Warm.t;
  parent : Forks.t;
  runner : Test_run.runner option;
  serving : Serving.t;
  tell : string -> unit;
  mutable settings : (string * string) list;
  (* what was saved, and what came of it *)
  mutable saved : string list; (* since the pages and the server had everything *)
  mutable since : float;
  mutable is_wrong : bool;
  mutable is_stale : bool; (* the server has not what is compiled *)
  mutable answers : Served.answer list; (* that nobody was told of *)
  mutable styles : string option; (* of the components, as the pages have them *)
  (* the server *)
  mutable state : int; (* what the server says it is *)
  mutable shown : int; (* what the pages were told last *)
  mutable next : next;
  mutable is_up : bool;
  mutable heard : string; (* a line that has not ended *)
  mutable number : int;
  mutable has_ended : bool;
  mutable is_told_broken : bool;
  (* the tests *)
  mutable untested : string list;
  mutable run : run option;
  misfit : Misfit.t;
  mutable once_more : float option; (* when they are tried again *)
  (* what dune has made of it *)
  foundation : (string * (float * int)) list;
  mutable archives : (string * (float * int)) list;
  mutable is_page_another : bool;
  mutable to_tell : event list;
  mutable is_first : bool; (* nothing of the app was built, and there is no answer without an error yet *)
  mutable is_awaited : bool; (* a server is wanted as soon as the parent has the packages *)
}

let now = Unix.gettimeofday
let ( / ) = Filename.concat
let read file = try In_channel.with_open_bin file In_channel.input_all with Sys_error _ -> ""
let at (places : Side.places) path = if places.home = "" then path else places.home / path
let state_name number = Printf.sprintf "%d-%d" (Unix.getpid ()) number
let styles_now t = News.styles (read (t.places.own / "default" / at t.places "styles.ml"))

let stamps files = List.map (fun file -> (file, Side.stamp file)) files
let are_new stamps = List.filter_map (fun (file, was) -> if Side.stamp file = was then None else Some file) stamps
let archives (program : Program.t) = List.filter_map (function Program.Archive file -> Some file | Library _ -> None) program.own

let listen t = Forks.listen t.parent
let settings t settings = t.settings <- settings
let pages t = Warm.served t.warm

let start_now t =
  Forks.tell_visitors t.parent None;
  t.is_up <- false;
  t.heard <- "";
  let settings = (Wire.env_web_root, Served.root (pages t)) :: (Wire.env_dev_state, state_name t.state) :: (Wire.env_hold_reload, "1") :: t.settings in
  Serving.start t.serving ~folder:t.places.root ~settings (Warm.server t.warm)

(* one database is for one server at a time, so the one that runs is not ended before the next one can begin *)
let start_when_loaded t =
  t.is_stale <- false;
  if Forks.state t.parent = Loading then t.is_awaited <- true else start_now t

let start t =
  if t.next = Shown then t.next <- Decided { patch = None };
  start_when_loaded t

let tell_visitors t text = Forks.tell_visitors t.parent (Some text)

let stop_tests t = Option.iter (fun run -> Test_run.stop run.tests) t.run; t.run <- None

let save t files =
  if t.saved = [] then t.since <- now ();
  t.saved <- List.filter (fun file -> not (List.mem file t.saved)) files @ t.saved;
  stop_tests t;
  Misfit.is_over t.misfit;
  t.once_more <- None;
  Warm.save t.warm files

(* ---- the tests ---- *)

let run_tests t which =
  match (t.runner, Warm.tests t.warm which) with
  | None, _ | _, None -> false
  | Some runner, Some tests ->
    let built = t.places.dune / "default" in
    let libraries = List.map (fun (name, folder) -> (name, built / folder)) tests.libraries in
    let files = (Warm.program t.warm).for_tests @ tests.files in
    t.run <- Some { tests = Test_run.start t.parent runner ~folder:built ~files ~only:tests.only ~libraries; since = now () };
    true

let test t = if t.untested = [] || not (run_tests t (`Concerned_by t.untested)) then (t.untested <- []; [ Tested None ]) else []

let hear_tests t =
  match Option.bind t.run (fun run -> Option.map (fun result -> (run, result)) (Test_run.result run.tests)) with
  | None -> []
  | Some (run, result) ->
    t.run <- None;
    if result.failed = 0 && not result.does_not_fit then t.untested <- [];
    match if result.does_not_fit then Misfit.again t.misfit else None with
    | Some pause -> t.once_more <- Some (now () +. pause); []
    | None -> [ Tested (Some { result; ms = (now () -. run.since) *. 1000. }) ]

let test_once_more t =
  match t.once_more with
  | Some at when now () >= at && t.run = None -> t.once_more <- None; test t
  | _ -> []

(* ---- from the start ---- *)

(* A library in C can be another one while the archive that names it is the same. *)
let in_c (program : Program.t) =
  let below folder = List.filter_map (fun name -> if Filename.extension name = ".so" then Some (folder / name) else None) (try Array.to_list (Sys.readdir folder) with Sys_error _ -> []) in
  List.concat_map below program.stubs

let is_broken parent = match Forks.state parent with Broken _ -> true | Loading | Ready -> false
let close t = Forks.close t.parent; Warm.close t.warm

let start_parent (places : Side.places) ~instead_of (program : Program.t) =
  let ( let* ) = Result.bind in
  let folder = places.own / "programs" in
  let* runner = Test_run.runner ~ocamlc:program.ocamlc ~folder ~packages:program.packages in
  let its how = how ~ocamlc:program.ocamlc ~folder ~stubs:program.stubs ~settings:[] program.packages in
  let from_nothing () = Option.iter close instead_of; Result.map (fun parent -> (parent, Serving.create parent)) (its Forks.start) in
  let* parent, serving =
    match instead_of with
    | Some { parent; serving; _ } when not (is_broken parent) -> Result.map (fun () -> (parent, serving)) (its (Forks.again parent))
    | _ -> from_nothing ()
  in
  Ok (runner, parent, serving)

let create (places : Side.places) ?known ?build ~ask ~settings ~tell ?instead_of () =
  let ( let* ) = Result.bind in
  (* Loading the packages takes as long as all the rest, and only which ones has to be known for it *)
  let early = Option.map (fun rules -> start_parent places ~instead_of (Warm.program_by places rules)) known in
  let warm =
    try Warm.create places ?known ?build ~ask ()
    with why -> (match early with Some (Ok (_, parent, _)) when instead_of = None -> Forks.close parent | _ -> ()); raise why
  in
  let program = Warm.program warm in
  let* runner, parent, serving = match early with Some started -> started | None -> start_parent places ~instead_of program in
  Option.iter (fun old -> stop_tests old; Warm.close old.warm) instead_of;
  let t =
    { places; warm; parent; runner; serving; tell; settings; saved = []; since = now (); is_wrong = false; is_stale = false; answers = []; styles = None; next = Shown; shown = Option.fold ~none:0 ~some:(fun old -> old.shown) instead_of; state = Option.fold ~none:0 ~some:(fun old -> old.state + 1) instead_of;
      is_up = false; heard = ""; number = Option.fold ~none:0 ~some:(fun old -> old.number) instead_of; has_ended = false; is_told_broken = false; untested = []; run = None; misfit = Misfit.create (); once_more = None; foundation = stamps (places.fennec :: program.ocamlc :: program.packages @ program.for_tests @ in_c program); archives = stamps (archives program); is_page_another = false; to_tell = []; is_first = build <> None; is_awaited = false }
  in
  t.styles <- styles_now t;
  t.untested <- (if instead_of = None then [] else List.filter (fun file -> Filename.extension file = ".cmo") (Warm.server warm));
  if instead_of <> None then t.to_tell <- test t;
  Ok t

(* ---- the pages and the server ---- *)

(* The server that is up and the scripts belong together: now the pages can know. A patch is in a file, for it can be longer than a line. The server reads it at once. *)
let show t =
  match t.next with
  | Decided { patch } when t.is_up ->
    (match patch with
     | None -> t.tell Wire.release_frame
     | Some patch ->
       let file = t.places.own / "news" / (string_of_int (t.state mod 8) ^ ".json") in
       Side.write file patch;
       t.tell (Wire.patch_frame ^ file));
    t.shown <- t.state;
    t.next <- Shown
  | Shown | Undecided | Decided _ -> ()

let told t what =
  let answers = t.answers in
  t.saved <- [];
  t.answers <- [];
  t.is_page_another <- false;
  [ Served { what; wrong = List.concat_map (fun (answer : Served.answer) -> answer.wrong) answers; ms = (now () -. t.since) *. 1000. } ]

(* [Some] when the pages can take over what is new without being loaded again *)
let patch t =
  let styles = styles_now t in
  let fits = t.shown = t.state - 1 && News.fits ~read:(fun file -> read (t.places.root / file)) ~saved:t.saved t.answers in
  let patch = if fits then Some (News.patch ~from:(state_name t.shown) ~into:(state_name t.state) ~styles:(if styles = t.styles then None else styles) (List.hd t.answers)) else None in
  t.styles <- styles;
  patch

let rec settle t =
  let pages_wait = Served.is_working (pages t) in
  if Warm.is_working t.warm then []
  else if t.is_wrong || Warm.is_behind t.warm then begin
    (* what was fine last is not kept from the pages, and a sheet goes with that *)
    if t.next = Undecided && not pages_wait then t.next <- Decided { patch = None };
    let sheets, others = List.partition (fun (answer : Served.answer) -> answer.sheets <> [] && answer.scripts = [] && answer.wrong = []) t.answers in
    if t.is_wrong && sheets <> [] then (t.answers <- others; t.tell "css");
    []
  end
  else if t.is_stale then begin
    t.state <- t.state + 1;
    t.next <- Undecided;
    start_when_loaded t;
    settle t
  end
  else if pages_wait then []
  else if t.next = Undecided then begin
    let patch = patch t in
    t.next <- Decided { patch };
    told t (if patch = None then Server else Patched)
  end
  else if t.saved <> [] then begin
    let some what = List.exists what t.answers in
    if t.is_page_another || some (fun answer -> answer.scripts <> [] || answer.files <> []) then (t.tell "reload"; told t Page)
    else if some (fun answer -> answer.sheets <> []) then (t.tell "css"; told t Styles)
    else told t Nothing
  end
  else []

let lines t text =
  match List.rev (String.split_on_char '\n' (t.heard ^ text)) with
  | rest :: lines -> t.heard <- rest; List.rev lines
  | [] -> []

let hear_server t =
  match Serving.running t.serving with
  | None -> []
  | Some { number; pid; status } ->
    if Serving.is_starting t.serving then []
    else begin
      let started = if number <> t.number && pid <> None then (t.number <- number; t.has_ended <- false; [ Started (Option.get pid) ]) else [] in
      let written = lines t (Serving.said t.serving) in
      if List.exists (fun line -> Wire.starts_with line Wire.urls_prefix) written then t.is_up <- true;
      let written = List.map (fun line -> Line line) written in
      let ended =
        match status with
        | Some status when not t.has_ended ->
          t.has_ended <- true;
          t.is_up <- false;
          let last = if t.heard = "" then [] else [ Line t.heard ] in
          t.heard <- "";
          last @ [ Ended status ]
        | _ -> []
      in
      started @ written @ ended
    end

let waiting t = Warm.waiting t.warm @ Served.waiting (pages t) @ Forks.waiting t.parent
let is_working t = Warm.is_working t.warm || Served.is_working (pages t) || t.saved <> []
let is_up t = t.is_up && not (t.is_stale || t.is_awaited || Serving.is_starting t.serving)

let is_changed t files =
  if files <> [] then begin
    t.is_stale <- true;
    Forks.changed t.parent files;
    t.untested <- files @ List.filter (fun file -> not (List.mem file files)) t.untested
  end

let step t =
  let before = t.to_tell in
  t.to_tell <- [];
  let compiled =
    match Warm.step t.warm with
    | None -> []
    | Some answer ->
      t.is_wrong <- answer.wrong <> [];
      is_changed t answer.server;
      (* as when dune has built it: the tests that somebody wants are those of what is saved from now on *)
      if t.is_first && not (t.is_wrong || Warm.is_behind t.warm) then (t.is_first <- false; t.untested <- []);
      (* the server takes longest, so nothing is done before it is asked for *)
      let served = if t.is_stale then settle t else [] in
      (Compiled answer :: served) @ (if t.is_wrong || Warm.is_behind t.warm then [] else test t)
  in
  Option.iter (fun answer -> t.answers <- answer :: t.answers) (Served.step (pages t));
  let served = settle t in
  Forks.step t.parent;
  if t.is_awaited && Forks.state t.parent <> Loading then (t.is_awaited <- false; start_now t);
  Serving.step t.serving;
  let broken = match Forks.state t.parent with Broken why when not t.is_told_broken -> t.is_told_broken <- true; [ Broken why ] | _ -> [] in
  let tested = hear_tests t in
  let tested = tested @ test_once_more t in
  let of_server = hear_server t in
  show t;
  before @ compiled @ served @ tested @ of_server @ broken

let warm t = t.warm
let foundation t = List.map fst t.foundation

let other_foundation t = are_new t.foundation

let dune_has_built t =
  if other_foundation t <> [] || Warm.is_outgrown t.warm then `Anew
  else begin
    let compared = Warm.agrees t.warm in
    let that_are verdict = List.filter_map (fun (file, its) -> if its = verdict then Some file else None) compared in
    let others = that_are Another in
    let archives = are_new t.archives in
    t.archives <- stamps (List.map fst t.archives);
    let modules, others_of_pages = List.partition (fun file -> List.mem (Filename.extension file) [ ".cmo"; ".cmi" ]) others in
    let loaded files = List.filter_map (fun file -> let own = t.places.own / "default" / file in if Filename.extension file = ".cmo" && Sys.file_exists own then Some own else None) files in
    (* whatever is linked from now on has to be of one kind, and nothing else is to be done about it *)
    Forks.changed t.parent (loaded (that_are Same_meaning));
    t.is_wrong <- false;
    t.answers <- [];
    t.is_page_another <- others_of_pages <> [];
    is_changed t (loaded modules @ archives);
    if modules <> [] then t.is_stale <- true;
    if t.is_page_another && t.saved = [] then t.saved <- others_of_pages;
    if t.is_stale || t.saved <> [] then t.to_tell <- t.to_tell @ test t;
    match others @ archives with [] -> `Same | others -> `Otherwise others
  end
