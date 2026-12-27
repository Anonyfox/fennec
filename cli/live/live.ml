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
type run = { tests : Test_run.t; is_whole : bool; since : float }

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
  mutable state : int; (* what the pages show, by the server's name for it *)
  mutable is_held : bool; (* it lets no page know that it is another one until the page can have its new script *)
  mutable is_up : bool;
  mutable heard : string; (* a line that has not ended *)
  mutable number : int;
  mutable has_ended : bool;
  mutable is_told_broken : bool;
  (* the tests *)
  mutable untested : string list;
  mutable run : run option;
  (* what dune has made of it *)
  foundation : (string * (float * int)) list;
  mutable archives : (string * (float * int)) list;
  mutable is_page_another : bool;
  mutable to_tell : event list;
  mutable before : t option; (* it serves until this one can *)
  mutable is_awaited : bool; (* a server was wanted meanwhile *)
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

let listen t = Serving.listen t.serving
let settings t settings = t.settings <- settings
let pages t = Warm.served t.warm

let start_now t =
  Forks.tell_visitors t.parent None;
  t.is_stale <- false;
  t.is_held <- Served.is_working (pages t);
  t.is_up <- false;
  t.heard <- "";
  let its_own = (Wire.env_dev_state, state_name t.state) :: (if t.is_held then [ (Wire.env_hold_reload, "1") ] else []) in
  let settings = (Wire.env_web_root, Served.root (pages t)) :: t.settings in
  Serving.start t.serving { folder = t.places.root; settings; its_own; files = Warm.server t.warm; settled = Warm.settled t.warm }

let start t = if t.before = None then start_now t else t.is_awaited <- true
let tell_visitors t text = Forks.tell_visitors t.parent (Some text)

let stop_tests t = Option.iter (fun run -> Test_run.stop run.tests) t.run; t.run <- None

let save t files =
  if t.saved = [] then t.since <- now ();
  t.saved <- List.filter (fun file -> not (List.mem file t.saved)) files @ t.saved;
  stop_tests t;
  Warm.save t.warm files

(* ---- the tests ---- *)

let run_tests ?(is_whole = false) ?since t which =
  match t.runner, Warm.tests ~whole:is_whole t.warm which with
  | None, _ | _, None -> false
  | Some runner, Some tests ->
    let built = t.places.dune / "default" in
    let libraries = List.map (fun (name, folder) -> (name, built / folder)) tests.libraries in
    let files = (Warm.program t.warm).for_tests @ tests.files in
    let since = Option.value since ~default:(now ()) in
    t.run <- Some { tests = Test_run.start t.parent runner ~folder:built ~files ~only:tests.only ~libraries; is_whole; since };
    true

let test t = if t.untested = [] || not (run_tests t (`Concerned_by t.untested)) then (t.untested <- []; [ Tested None ]) else []

let hear_tests t =
  match t.run with
  | None -> []
  | Some run -> (
    match Test_run.result run.tests with
    | None -> []
    | Some result ->
      t.run <- None;
      (* only what they name was loaded. A module that has to be there without being named is missing then, so a test that fails is asked again *)
      if (result.failed > 0 || result.does_not_fit) && (not run.is_whole) && run_tests ~is_whole:true ~since:run.since t (`Concerned_by t.untested) then []
      else begin
        if result.failed = 0 && not result.does_not_fit then t.untested <- [];
        [ Tested (Some { result; ms = (now () -. run.since) *. 1000. }) ]
      end)

(* ---- from the start ---- *)

(* A library in C can be another one while the archive that names it is the same. *)
let in_c (program : Program.t) =
  let below folder = List.filter_map (fun name -> if Filename.extension name = ".so" then Some (folder / name) else None) (try Array.to_list (Sys.readdir folder) with Sys_error _ -> []) in
  List.concat_map below program.stubs

let create (places : Side.places) ~ask ~settings ~tell ?instead_of () =
  let ( let* ) = Result.bind in
  let warm = Warm.create places ~ask in
  let program = Warm.program warm in
  let folder = places.own / "programs" in
  let* runner = Test_run.runner ~ocamlc:program.ocamlc ~folder ~packages:program.packages in
  let* parent = Forks.start ~ocamlc:program.ocamlc ~folder ~stubs:program.stubs ~settings:[] program.packages in
  let t =
    { places; warm; parent; runner; serving = Serving.create parent; tell; settings; saved = []; since = now (); is_wrong = false; is_stale = false; answers = []; styles = None; state = 0; is_held = false;
      is_up = false; heard = ""; number = 0; has_ended = false; is_told_broken = false; untested = []; run = None; foundation = stamps (places.fennec :: program.ocamlc :: program.packages @ program.for_tests @ in_c program); archives = stamps (archives program); is_page_another = false; to_tell = []; before = instead_of; is_awaited = false }
  in
  t.styles <- styles_now t;
  t.untested <- (if instead_of = None then [] else List.filter (fun file -> Filename.extension file = ".cmo") (Warm.server warm));
  if instead_of <> None then t.to_tell <- test t;
  Ok t

(* ---- the pages and the server ---- *)

(* A file, for a patch can be longer than a line. The server reads it at once *)
let send t patch =
  let file = t.places.own / "news" / (string_of_int (t.state mod 8) ^ ".json") in
  Side.write file patch;
  t.tell (Wire.patch_frame ^ file)

let told t what =
  let answers = t.answers in
  t.saved <- [];
  t.answers <- [];
  t.is_page_another <- false;
  [ Served { what; wrong = List.concat_map (fun (answer : Served.answer) -> answer.wrong) answers; ms = (now () -. t.since) *. 1000. } ]

let is_drawn file = List.mem (Filename.extension file) [ ".mlx"; ".css" ]

let settle t =
  let pages_wait = Served.is_working (pages t) in
  if t.is_held && t.is_up && not pages_wait then (t.is_held <- false; t.tell Wire.release_frame);
  if Warm.is_working t.warm || Warm.is_behind t.warm then []
  else if t.is_wrong then begin
    (* the pages have what was fine last, and a sheet goes with that *)
    let sheets, others = List.partition (fun (answer : Served.answer) -> answer.sheets <> [] && answer.scripts = [] && answer.wrong = []) t.answers in
    if sheets <> [] then (t.answers <- others; t.tell "css");
    []
  end
  else if t.is_stale then begin
    (* what is only drawn can be taken over, and that is told by the server that the pages are connected to: so the next one waits for the script *)
    let can_fit = t.is_up && List.for_all is_drawn t.saved in
    if can_fit && pages_wait then []
    else begin
      let from = state_name t.state in
      t.state <- t.state + 1;
      let styles = styles_now t in
      let fits = can_fit && News.fits ~read:(fun file -> read (t.places.root / file)) ~saved:t.saved t.answers in
      if fits then send t (News.patch ~from ~into:(state_name t.state) ~styles:(if styles = t.styles then None else styles) (List.hd t.answers));
      t.styles <- styles;
      start t;
      told t (if fits then Patched else Server)
    end
  end
  else if t.saved <> [] && not pages_wait then begin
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

let rec waiting t = Option.fold ~none:[] ~some:waiting t.before @ Warm.waiting t.warm @ Served.waiting (pages t) @ Serving.waiting t.serving
let is_working t = Warm.is_working t.warm || Served.is_working (pages t) || t.saved <> []
let is_up t = t.before = None && t.is_up && not (t.is_stale || Serving.is_starting t.serving)

let is_changed t files =
  if files <> [] then begin
    t.is_stale <- true;
    Serving.changed t.serving files;
    t.untested <- files @ List.filter (fun file -> not (List.mem file files)) t.untested
  end

let rec close t = Option.iter close t.before; t.before <- None; stop_tests t; Serving.close t.serving; Forks.close t.parent

(* One database is for one server at a time. So the other one ends when this one has its packages, and not before *)
let succeed t old =
  if Forks.state t.parent <> Loading then begin
    close old;
    t.before <- None;
    if t.is_awaited then (t.is_awaited <- false; start_now t)
  end

let rec step t =
  Option.iter (fun old -> ignore (step old); succeed t old) t.before;
  let before = t.to_tell in
  t.to_tell <- [];
  let compiled =
    match Warm.step t.warm with
    | None -> []
    | Some answer ->
      t.is_wrong <- answer.wrong <> [];
      is_changed t answer.server;
      Compiled answer :: (if t.is_wrong || Warm.is_behind t.warm then [] else test t)
  in
  Option.iter (fun answer -> t.answers <- answer :: t.answers) (Served.step (pages t));
  let served = settle t in
  Serving.step t.serving;
  let broken = match Forks.state t.parent with Broken why when not t.is_told_broken -> t.is_told_broken <- true; [ Broken why ] | _ -> [] in
  let tested = hear_tests t in
  before @ compiled @ served @ tested @ hear_server t @ broken

let warm t = t.warm

let dune_has_built t =
  if are_new t.foundation <> [] || Warm.is_outgrown t.warm then `Anew
  else begin
    let others = List.filter_map (fun (file, is_same) -> if is_same then None else Some file) (Warm.agrees t.warm) in
    let archives = are_new t.archives in
    t.archives <- stamps (List.map fst t.archives);
    let modules, others_of_pages = List.partition (fun file -> List.mem (Filename.extension file) [ ".cmo"; ".cmi" ]) others in
    let loaded = List.filter_map (fun file -> let own = t.places.own / "default" / file in if Filename.extension file = ".cmo" && Sys.file_exists own then Some own else None) modules in
    t.is_wrong <- false;
    t.answers <- [];
    t.is_page_another <- others_of_pages <> [];
    is_changed t (loaded @ archives);
    if modules <> [] then t.is_stale <- true;
    if t.is_page_another && t.saved = [] then t.saved <- others_of_pages;
    if t.is_stale || t.saved <> [] then t.to_tell <- t.to_tell @ test t;
    match others @ archives with [] -> `Same | others -> `Otherwise others
  end
