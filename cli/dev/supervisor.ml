(* See supervisor.mli. *)

module Live = Fennec_live.Live
module Forks = Fennec_forks.Forks
module Misfit = Fennec_forks.Misfit
module Warm = Fennec_loop.Warm
module Side = Fennec_loop.Side
module Picture = Fennec_loop.Picture
module Watch = Fennec_watch.Watch
module Wire = Fennec_host.Dev_proto
module Journal = Fennec_fastlane.Journal
module Desk = Fennec_fastlane.Desk
module Door = Fennec_fastlane.Door

let now = Unix.gettimeofday
let ( / ) = Filename.concat

(* So long is nobody waiting any more, and dune begins. *)
let quiet = 2.

(* So long a verdict waits for a server that neither serves nor ends. *)
let trial = 5.

(* A dune that is not ours has the folder. *)
let turn = 2.

type agents = { journal : Journal.t; desk : Door.visitor Desk.t; door : Door.t }

type t = {
  ui : Ui.t;
  app : App.t;
  port : int;
  where : Paw.Listener.t;
  places : Side.places;
  control : string; (* the socket on which a server hears of changes *)
  gateway : string;
  watched : string; (* the app, by name *)
  agents : agents;
  tell_of_debug : unit Lazy.t;
  record_pids : dune:int option -> server:int option -> unit;
  progress : Dune_progress.t;
  limiter : Crash_limiter.t;
  misfit : Misfit.t;
  mutable live : Live.t option; (* once all is built *)
  mutable settings : Dot_env.t;
  mutable layout : float * int; (* of the file that says how the app is built *)
  mutable prompt : Prompt.t option;
  (* dune *)
  mutable build : Dune_build.t option;
  mutable is_out_of_date : bool; (* what the one that runs builds *)
  mutable building : (string * Left_off.look) list; (* the files as they were when it began *)
  mutable begins_itself : bool; (* dune is only to make what the app stands on, and all of it is compiled here *)
  is_new : bool; (* nothing of the app is built *)
  mutable lacking : (string * (float * int)) list; (* while dune finds something wrong: where packages are installed, for one can be missing or be too old *)
  mutable updated : (float * (float * int) list) option; (* what it stands on is another one, as it looked at that time *)
  mutable looked : float; (* when that was asked last *)
  program : float * int; (* this one, as it was when it began *)
  mutable remembered : Live.t option; (* whose foundation is written down *)
  mutable is_first_served : bool; (* and since then a browser has not got anything yet *)
  mutable is_unproven : bool; (* this one goes on from where the last one left off, or has compiled all by itself, and dune has not looked at it *)
  seen : (string, unit) Hashtbl.t; (* files that somebody has saved, which dune may have no copy of *)
  mutable unbuilt : string list; (* what was saved since dune was fine, and *)
  mutable is_lost : bool; (* [live] cannot go on: dune builds, and another one begins from that *)
  mutable lost_with : float; (* the save of that moment *)
  mutable is_wanted : bool; (* somebody waits for its answer: only dune knows what comes of these *)
  mutable not_before : float;
  mutable was_wrong : bool; (* the last word on the files as they are, whoever had it *)
  (* what nobody has been told *)
  mutable untold : Untold.t option;
  mutable since : float; (* of the last save *)
  mutable needed : float; (* the last time that somebody saved, asked or looked at a page *)
  (* the server *)
  mutable ports : int list;
  mutable have : int list; (* those of them that are ours *)
  mutable is_blocked : bool; (* somebody else has one of them *)
  mutable server : int option;
  mutable started : float;
  mutable is_ready : bool; (* there was one that served *)
  mutable is_told_down : bool;
  mutable again : float option; (* when it is tried once more *)
  mutable words : string list; (* of the app on this server, the last one first *)
  mutable heard : string list; (* what the one before said until it ended: a try says it again, and it is shown once *)
}

(* ---- telling ---- *)

let related t find file = Option.fold ~none:[] ~some:(fun live -> find (Live.warm live) file) t.live
let affected t ?backend files = Affected.classify ?backend ~dependents:(related t Warm.users) files

let emit t verdict =
  let kind, summary, trigger, ms, fields = Verdict.agent_event verdict and findings = Verdict.findings verdict in
  Journal.emit t.agents.journal ~kind ~summary ?trigger:(if trigger = [] then None else Some trigger) ~ms ~fields ~findings ();
  let told ~tests = Desk.told t.agents.desk ~summary ~tests ~reads:(related t Warm.needs) findings in
  match verdict with
  | Ready _ | Build_failed _ -> told ~tests:false
  | Build_ok { tests; _ } -> told ~tests:(tests <> No_tests)
  (* a server that starts or ends by itself is nobody's save *)
  | Server_crash _ | Server_restart | Stopped -> ()
let is_up t = Option.fold ~none:false ~some:Live.is_up t.live
let is_serving t = t.server <> None

let tell t ?as_ untold =
  t.untold <- None;
  let verdict = Untold.verdict untold ~now:(now ()) ~affected:(affected t ~backend:(Untold.wants_server untold) (Untold.files untold)) in
  emit t (Build_ok (match as_ with None -> verdict | Some served -> { verdict with served }))

(* the ones that are known to be wrong, and a page or a server from before still answers *)
let fail t ?(files = Option.fold ~none:[] ~some:Untold.files t.untold) said =
  t.untold <- None;
  t.was_wrong <- true;
  Ui.failed t.ui ~raw:said ~serving:(is_serving t);
  emit t (Build_failed { trigger = files; diagnostics = Diagnostics.parse said; raw = said; last_good_serving = is_serving t; affected = affected t files })

let on_untold t change = t.untold <- Some (change (match t.untold with Some untold -> untold | None -> Untold.saved None ~now:(now ()) []))

(* A server from before the save says nothing about it, neither with its start nor with its end. *)
let is_older_than_save t = match t.untold with Some untold -> Untold.files untold <> [] && t.started < t.since | None -> false

(* Whether all is there that a verdict speaks of. *)
let judge t =
  match t.untold with
  | Some untold when Untold.is_whole untold ->
    if (not (Untold.wants_server untold)) || is_up t then tell t untold
    else if (not (t.is_told_down || t.is_blocked)) && now () -. Float.max t.started t.since > trial then (tell t untold ~as_:Backend_slow; t.is_told_down <- true)
  | _ -> ()

(* ---- the server ---- *)

let is_free where port =
  let sockets, held = Port.take where [ port ] in
  List.iter Unix.close sockets;
  held = []

let tell_down t crash =
  (match t.untold with
   | Some untold -> tell t untold ~as_:(Backend_crash crash)
   | None -> if not t.is_told_down then emit t (Server_crash crash));
  Option.iter (fun live -> Live.tell_visitors live (Down_page.response ~ending:crash.ending ~said:crash.said)) t.live;
  t.is_told_down <- true

let name_holder t port =
  match Port.foreign_holder ~exe:(App.server t.app) port with
  | Some (pid, program) ->
    let program = if String.length program > 60 then String.sub program 0 57 ^ "…" else program in
    Ui.notice t.ui Error (Printf.sprintf "port %d is held by another process — pid %d: %s" port pid program);
    Ui.notice t.ui Error (Printf.sprintf "free it with:  kill %d   (then save any file to retry)" pid);
    tell_down t { ending = Printf.sprintf "found port %d held by another process (pid %d: %s)" port pid program; said = [] }
  | None ->
    Ui.notice t.ui Error (Printf.sprintf "port %d is in use — free it and save any file to retry" port);
    tell_down t { ending = Printf.sprintf "found port %d in use" port; said = [] }

(* The parent of all servers opens the ports, and keeps them from one server to the next. What stands in the way is told before that, and a server of ours that was left behind is
   ended. *)
let open_ports t live =
  if t.ports <> t.have || t.is_blocked then begin
    let keep, wanted = List.partition (fun port -> List.mem port t.have) t.ports in
    let sockets, held = Port.take t.where wanted in
    let cleared = List.filter (Port.reclaim ~exe:(App.server t.app)) held in
    List.iter (fun port -> Ui.notice t.ui Warn (Printf.sprintf "cleared a leftover dev server on :%d" port)) cleared;
    let more, held = Port.take t.where held in
    let sockets = sockets @ more in
    if held = [] then (Live.listen live ~keep sockets; t.have <- t.ports);
    List.iter Unix.close sockets;
    t.is_blocked <- held <> [];
    Option.iter (name_holder t) (List.nth_opt held 0)
  end

let ports_of_app t =
  let text = try In_channel.with_open_bin (t.app.home / "server.ml") In_channel.input_all with Sys_error _ -> "" in
  t.port :: List.filter_map (fun (_, address) -> Port.port_of_url address) (Fennec_routes.Endpoints.addresses ~port:t.port (Fennec_routes.Endpoints.read text))

let wants_ports t live ports =
  let ports = List.sort_uniq compare ports in
  if ports <> t.ports || t.is_blocked then (t.ports <- ports; open_ports t live)

let start_server t live =
  t.again <- None;
  if t.is_blocked then open_ports t live;
  if not t.is_blocked then Live.start live

(* The settings of this one server: those in [.env] first, for what is Fennec's counts. *)
let settings t =
  Dot_env.for_app t.settings
  @ [ (Wire.env_mode, "development"); (Wire.env_livereload, t.control); (Wire.env_dev_ui, "1"); (Wire.env_port, string_of_int t.port) ]

let ping control line =
  try
    let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
    Unix.connect socket (ADDR_UNIX control);
    ignore (Unix.write_substring socket (line ^ "\n") 0 (String.length line + 1))
  with Unix.Unix_error _ -> ()

let on_up t live urls =
  t.words <- [];
  t.heard <- [];
  wants_ports t live (ports_of_app t @ List.filter_map (fun (_, url) -> Port.port_of_url url) urls);
  Ui.ready t.ui ~urls ~gateway:t.gateway ~backend:(Dev_db.summary ()) ~dir:t.watched;
  let was_down = t.is_told_down in
  t.is_told_down <- false;
  if not t.is_ready then begin
    t.is_ready <- true;
    (* that it serves says it all, but for what was saved while nobody looked: that has tests, and a verdict of its own *)
    let is_more_to_say = is_older_than_save t || (t.is_unproven && Option.fold ~none:false ~some:(fun untold -> Untold.files untold <> []) t.untold) in
    if not is_more_to_say then t.untold <- None;
    emit t (Ready { url = t.gateway; dir = t.watched })
  end
  else if was_down && t.untold = None then (Ui.notice t.ui Info "the server is up again"; emit t Server_restart)

let kept_words = 60

let on_line t live line =
  match Server_line.classify_line line with
  | Urls urls -> on_up t live urls
  | Port_busy port -> t.words <- Printf.sprintf "port %d is in use" port :: t.words; t.is_blocked <- true; name_holder t port
  | Http access ->
    t.needed <- now ();
    Ui.http t.ui access;
    if access.status = 500 && access.error <> None then Lazy.force t.tell_of_debug;
    (* a stream of its own: a request that fails is nobody's edit *)
    if Paw.Access.is_error access then Journal.emit_error t.agents.journal access
  | Chatter -> ()
  | App_log line -> (
    t.words <- List.filteri (fun i _ -> i < kept_words) (line :: t.words);
    match t.heard with
    | same :: rest when same = line -> t.heard <- rest
    | _ -> t.heard <- []; Ui.app t.ui line)

let on_end t status =
  t.server <- None;
  let said = List.rev t.words in
  t.heard <- said;
  t.words <- [];
  (* what the save comes to starts one, and if it is wrong, this one is tried again *)
  if is_older_than_save t then t.again <- Some (now ())
  else if not t.is_blocked then
    match if Forks.does_not_fit status then Misfit.again t.misfit else None with
    | Some pause -> t.again <- Some (now () +. pause)
    | None ->
    let is_news = not t.is_told_down in
    let ending = Server_line.ending status in
    tell_down t { ending; said };
    match Crash_limiter.record t.limiter ~now:(now ()) () with
    | Give_up -> Ui.notice t.ui Error "the server does not stay up — fix the error and save to start it again"
    | Retry pause ->
      if is_news then begin
        Ui.notice t.ui Warn (Printf.sprintf "the server %s — trying again" ending);
        if List.exists (String.starts_with ~prefix:"Fatal error: exception") said then Lazy.force t.tell_of_debug
      end;
      t.again <- Some (now () +. pause)

(* ---- what comes of a save ---- *)

let said_of wrong = String.concat "\n" (List.map (fun (one : Side.wrong) -> one.said) wrong)

let warn t said =
  let problems = Diagnostics.parse said in
  Ui.warned t.ui problems;
  if t.is_ready && problems <> [] then on_untold t (fun untold -> Untold.warned untold problems)

let on_served t live what ms =
  let trigger = Option.fold ~none:[] ~some:Untold.files t.untold in
  (* since the save, and not since the first one that was wrong *)
  let ms = Some (Option.fold ~none:ms ~some:(fun untold -> (now () -. Untold.since untold) *. 1000.) t.untold) in
  (* one that is down is wanted again with whatever is saved *)
  let what = if what <> Live.Server && what <> Live.Patched && t.server = None then (start_server t live; Live.Server) else what in
  let served : Verdict.served_change =
    match what with
    | Nothing -> Ui.resolved t.ui ~ms; No_served_change
    | Styles -> Ui.restyled t.ui ~trigger ~ms; Css_only
    | Page -> Ui.reloaded t.ui ~trigger ~ms; Full_reload
    | Patched -> Ui.patched t.ui ~trigger ~ms; Patched
    | Server -> Ui.rebuilt t.ui ~trigger ~ms; Backend_restart
  in
  if served = Patched || served = Backend_restart then Option.iter Prompt.is_old t.prompt;
  (* what was saved has been told of already, with the server that went down: its tests too *)
  let is_told = t.untold = None in
  on_untold t (fun untold -> let untold = Untold.served untold served in if is_told then Untold.tested untold No_tests else untold)

let on_tested t = function
  | None -> if t.untold <> None then on_untold t (fun untold -> Untold.tested untold No_tests)
  | Some ({ result; ms } : Live.tested) ->
    (* none could be loaded: that is no success of any *)
    let failed = if result.does_not_fit then max 1 result.failed else result.failed in
    Ui.tested t.ui ~passed:result.passed ~failed ~ms;
    if failed > 0 then Ui.notice t.ui Warn ("tests failed:\n     " ^ String.concat "\n     " (String.split_on_char '\n' (String.trim result.said)));
    let told untold = Untold.tested untold (Tests { passed = result.passed; failed; ms; said = result.said }) in
    if t.untold <> None then on_untold t told
    (* Nobody has saved anything, and they ran again. After a build that failed, for a stylesheet as one, there is no verdict of theirs: they run again with the next save *)
    else if not t.was_wrong then on_untold t (fun untold -> told (Untold.served untold No_served_change))

let on_event t live : Live.event -> unit = function
  | Compiled { wrong = []; warned; _ } ->
    t.was_wrong <- false;
    Crash_limiter.reset t.limiter;
    Misfit.is_over t.misfit;
    if warned <> [] then warn t (said_of warned)
  | Compiled { wrong; warned; _ } -> fail t (said_of (wrong @ warned))
  | Served { wrong = _ :: _ as wrong; _ } -> fail t (said_of wrong)
  | Served { what; wrong = []; ms } ->
    (* the first of all, which nobody has saved anything for. The server can be up before the scripts are made: a page that is open already hears of them *)
    let is_first = t.untold = None && (t.is_first_served || not t.is_ready) in
    t.is_first_served <- false;
    if not is_first then on_served t live what ms
  | Tested tested -> on_tested t tested
  | Started pid ->
    t.server <- Some pid;
    t.started <- now ();
    t.again <- None;
    t.words <- [];
    t.record_pids ~dune:(Option.map Dune_build.pid t.build) ~server:t.server
  | Line line -> on_line t live line
  | Ended status -> on_end t status
  | Broken why ->
    Ui.notice t.ui Error ("the packages could not be loaded: " ^ why);
    t.server <- None;
    t.have <- [];
    tell_down t { ending = "could not load its packages"; said = String.split_on_char '\n' why }

(* ---- dune ---- *)

let start_dune t watch ~is_quiet =
  t.building <- Watch.files watch;
  let build = Dune_build.start ~root:t.app.root ~is_quiet [ (if t.begins_itself then App.foundation t.app else App.dev t.app) ] in
  t.build <- Some build;
  t.is_out_of_date <- false;
  t.record_pids ~dune:(Some (Dune_build.pid build)) ~server:t.server

let ask t targets =
  let rules env = Command.run ~env ([ "dune"; "rules" ] @ Build_dir.profile_flag () @ targets) in
  (* In the folder of its own, for a dune that builds has the other one. At the first start none does, and all that it makes to answer is needed there. *)
  let said = if t.begins_itself then rules [] else rules (Build_dir.describe_env ~root:t.app.root) in
  if not (Command.succeeded said) then failwith (String.trim said.err)
  else if t.begins_itself then Scaffold.subst ~find:(t.places.dune ^ "/") ~repl:(t.places.rules ^ "/") said.out
  else said.out

(* some archives, by their whole paths. In an app that was built once they can be there and be of before. *)
let have_built t files =
  let files = if t.is_new then List.filter (fun file -> not (Sys.file_exists file)) files else files in
  let context = Build_dir.context_dir ~root:t.app.root ^ "/" in
  let target file = if String.starts_with ~prefix:context file then Some (String.sub file (String.length context) (String.length file - String.length context)) else None in
  match List.filter_map target files with
  | [] -> ()
  | targets ->
    let said = Command.run ([ "dune"; "build" ] @ Build_dir.profile_flag () @ targets) in
    if not (Command.succeeded said) then failwith (String.trim said.err)

(* All of it from what dune has built. An older one serves until the new one does. *)
(* Nobody has foreseen that one, as a file that is not where it has to be. It can be left behind: what dune has made is there to begin with again. *)
let is_unforeseen = function Failure _ | Invalid_argument _ | Not_found | Sys_error _ | Unix.Unix_error _ -> true | _ -> false
let show_unforeseen = function Failure why -> why | why -> Printexc.to_string why

let go_live ?known ?build t =
  let before = t.live in
  let made = try Live.create t.places ?known ?build ~ask:(ask t) ~settings:(settings t) ~tell:(ping t.control) ?instead_of:before () with why when is_unforeseen why -> Error (show_unforeseen why) in
  Command.while_waiting ignore;
  match made with
  (* what was left there is not what it was taken for, so dune makes it anew *)
  | Error _ when known <> None -> t.is_wanted <- true
  | Error why -> fail t ~files:t.unbuilt ("fennec cannot work on this app: " ^ why)
  | Ok live ->
    t.live <- Some live;
    t.is_lost <- false;
    t.is_blocked <- false;
    (* the server that comes says which ones it needs, and until then nobody is to find one of them closed *)
    t.ports <- List.sort_uniq compare (t.ports @ ports_of_app t);
    open_ports t live;
    if not (t.is_blocked || build <> None) then Live.start live;
    if before <> None then begin
      Ui.rebuilt t.ui ~trigger:t.unbuilt ~ms:(Some ((now () -. t.since) *. 1000.));
      on_untold t (fun untold -> Untold.(served (saved (Some untold) ~now:(since untold) []) Backend_restart))
    end

(* It can be a file of its folder that cannot be written. What it knows can be half of it, so nothing is asked of it any more, while its server goes on. When the same
   save does it once more, dune cannot help and it is said. *)
let lose t why =
  let again = t.lost_with = t.since in
  t.is_lost <- true;
  t.lost_with <- t.since;
  let why = Printexc.to_string why in
  if again then fail t ~files:t.unbuilt ("fennec cannot go on with this: " ^ why ^ "\n`fennec clean` makes everything anew")
  else begin
    Ui.notice t.ui Warn ("fennec could not go on by itself, so dune builds: " ^ why);
    t.is_wanted <- true
  end

let on_foundation t =
  t.is_wanted <- false;
  t.was_wrong <- false;
  go_live t ~build:(have_built t);
  t.begins_itself <- false;
  t.is_first_served <- true;
  t.is_unproven <- true

let on_good_build t said =
  t.was_wrong <- false;
  let is_wanted = t.is_wanted and files = t.unbuilt in
  t.is_wanted <- false;
  if is_wanted || t.live = None then warn t said;
  (match t.live with
   | None -> go_live t
   | Some _ when t.is_lost -> go_live t
   | Some live -> (
     match try Live.dune_has_built live with why when is_unforeseen why -> Ui.notice t.ui Warn ("fennec begins again with what dune has made: " ^ show_unforeseen why); `Anew with
     | `Anew -> go_live t
     | `Same -> if t.untold = None then Ui.resolved t.ui ~ms:None
     | `Otherwise others ->
       if not is_wanted then begin
         on_untold t (fun _ -> Untold.saved None ~now:(now ()) files);
         Ui.notice t.ui Warn (Printf.sprintf "dune has made %s otherwise than fennec had, and dune's counts now" (match others with [ one ] -> one | _ -> Printf.sprintf "%d files" (List.length others)))
       end));
  (* The next [fennec dev] can begin with this. Unless dune has copied something wrongly: that is found when one begins with dune. *)
  let is_as_copied file = not (Stale_copies.is_other ~root:t.app.root ~context:(t.places.dune / "default") file) in
  (match t.live with
   | Some live when List.for_all is_as_copied files -> Left_off.keep ~root:t.app.root ~folder:t.app.folder { files = t.building; foundation = Live.foundation live; rules = Warm.rules (Live.warm live) }
   | _ -> ());
  t.unbuilt <- []

(* also after an error: what could be compiled has been *)
let remember_with t =
  match t.live with
  | Some live when (not t.is_lost) && not (Option.fold ~none:false ~some:(( == ) live) t.remembered) ->
    Compiled_with.keep ~root:t.app.root ~folder:t.app.folder (Live.foundation live);
    t.remembered <- Some live
  | _ -> ()

let where_packages_are () =
  let of_opam = Option.map (fun switch -> switch / "lib") (Sys.getenv_opt "OPAM_SWITCH_PREFIX") in
  List.filter (( <> ) "") (String.split_on_char ':' (Option.value (Sys.getenv_opt "OCAMLPATH") ~default:"")) @ Option.to_list of_opam

let on_build t (ended : Dune_build.ended) =
  t.build <- None;
  t.is_unproven <- false;
  Dune_progress.close t.progress;
  t.record_pids ~dune:None ~server:t.server;
  if t.is_out_of_date then ()
  else if Dune_build.is_locked_out ended then t.not_before <- now () +. turn
  else if not ended.is_good then begin
    let files = t.unbuilt in
    t.is_wanted <- false;
    t.unbuilt <- [];
    fail t ~files ended.said;
    t.lacking <- List.map (fun folder -> (folder, Side.stamp folder)) (where_packages_are ());
    remember_with t
  end
  else if t.begins_itself then on_foundation t
  else begin
    t.lacking <- [];
    on_good_build t ended.said;
    remember_with t
  end

(* ---- an update ---- *)

(* Somebody has updated Fennec, a package or the compiler while this runs. All begins again with that, this program too: it can be another one. opam takes its time and has a lock on its switch until
   all is there; whoever else writes there is given the time that a build waits. *)
let is_opam_done () =
  match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with
  | None -> true
  | Some switch -> (
    match Unix.openfile (switch / ".opam-switch" / "lock") [ O_RDWR; O_CLOEXEC ] 0 with
    | exception Unix.Unix_error _ -> true
    | lock -> Fun.protect ~finally:(fun () -> Unix.close lock) (fun () -> match Unix.lockf lock F_TEST 0 with () -> true | exception Unix.Unix_error _ -> false))

let look_after_foundation ?(at_most_each = 1.) t =
  if now () -. t.looked > at_most_each then begin
    t.looked <- now ();
    (* where a package is one of the project, dune itself is making it *)
    let is_being_made file = t.build <> None && String.starts_with ~prefix:(t.places.dune ^ "/") file in
    let program = Sys.executable_name in
    let others = (if Side.stamp program <> t.program then [ program ] else []) @ Option.fold ~none:[] ~some:Live.other_foundation t.live @ List.filter_map (fun (folder, was) -> if Side.stamp folder <> was then Some folder else None) t.lacking in
    if List.for_all is_being_made others then t.updated <- None
    else begin
      let looks = List.map Side.stamp (Option.fold ~none:[] ~some:Live.foundation t.live @ List.map fst t.lacking) in
      match t.updated with
      | Some (since, were) when were = looks ->
        if now () -. since > quiet && is_opam_done () then begin
          Ui.notice t.ui Info "Fennec or a package has been updated — starting again with it";
          Ending.now ~instead:(fun () -> On_demand.goes_on (); Again.start ()) ()
        end
      | _ -> t.updated <- Some (now (), looks)
    end
  end

(* ---- when dune builds ---- *)

let look_after_dune t watch =
  Option.iter (fun build -> Option.iter (on_build t) (Dune_build.ended build)) t.build;
  (* what dune would make now it would have to make again *)
  let start ~is_quiet =
    look_after_foundation t ~at_most_each:0.;
    if t.updated = None then start_dune t watch ~is_quiet
  in
  if t.build = None && t.updated = None && now () >= t.not_before then
    if t.is_wanted then start ~is_quiet:false
    else if (t.unbuilt <> [] || (t.is_unproven && (t.is_ready || t.is_told_down))) && (not t.was_wrong) && t.untold = None && now () -. t.since > quiet && Option.fold ~none:true ~some:(fun live -> t.is_lost || not (Live.is_working live)) t.live then
      start ~is_quiet:true

(* ---- saves ---- *)

(* [`Nothing] is built from it. [`Later] dune looks whether something is. *)
let kind_of t file =
  let is_there = Sys.file_exists (t.app.root / file) in
  let is_unknown () = not (Hashtbl.mem t.seen file || List.exists (fun folder -> Sys.file_exists (folder / "default" / file)) [ t.places.dune; t.places.own ]) in
  let own_path = if t.places.home = "" then Some file else Side.in_app t.places.home file in
  match Option.map (String.split_on_char '/') own_path with
  | Some [ ".env" ] -> `Settings
  | Some ("test" :: _ | "dist" :: _) -> `Nothing
  | _ when (Filename.basename file).[0] = '.' -> `Nothing
  (* an editor's, which came and went *)
  | _ when (not is_there) && is_unknown () -> `Nothing
  | Some _ when Picture.is_beside (Option.get own_path) && is_unknown () -> `Later
  (* a note, a log that somebody has this very program write: a rule can read it, but nobody waits for that *)
  | Some [ name ] when not (Warm.says_how name || List.mem (Filename.extension name) [ ".ml"; ".mli"; ".mlx" ]) -> `Later
  | None when Filename.extension file = ".md" -> `Later
  | _ -> `Save

let on_saves t files =
  t.since <- now ();
  List.iter (fun file -> Hashtbl.replace t.seen file ()) files;
  t.needed <- t.since;
  if t.untold = None then Journal.emit t.agents.journal ~kind:"building" ~summary:"building…" ();
  Desk.saved t.agents.desk files;
  t.untold <- Some (Untold.saved t.untold ~now:t.since files);
  t.unbuilt <- files @ List.filter (fun file -> not (List.mem file files)) t.unbuilt;
  t.is_out_of_date <- true;
  Option.iter Dune_build.stop t.build;
  match t.live with
  | None -> t.is_wanted <- true
  | Some _ when t.is_lost -> t.is_wanted <- true
  | Some live ->
    if List.mem (if t.places.home = "" then "server.ml" else t.places.home / "server.ml") files then wants_ports t live (ports_of_app t)
    else if t.is_blocked then open_ports t live;
    if Live.save live files = `Unknown then t.is_wanted <- true

let on_settings t =
  t.settings <- Dot_env.read ~home:t.app.home;
  List.iter (Ui.notice t.ui Warn) (Dot_env.mistakes t.settings);
  Option.iter (fun live -> Live.settings live (settings t); start_server t live; Ui.notice t.ui Info ".env has changed, and the server has it now") t.live

let take_in t files =
  let files = List.map (fun file -> (file, kind_of t file)) files in
  let of_kind kind = List.filter_map (fun (file, its) -> if its = kind then Some file else None) files in
  (* it is in a folder that is not looked into *)
  let layout = Side.stamp (t.app.home / App_dune.path) in
  let saves = of_kind `Save @ if layout = t.layout then [] else [ (if t.places.home = "" then App_dune.path else t.places.home / App_dune.path) ] in
  t.layout <- layout;
  if saves <> [] then on_saves t saves;
  t.unbuilt <- t.unbuilt @ of_kind `Later;
  if of_kind `Settings <> [] && Dot_env.has_changed t.settings then on_settings t

let look_at_files t watch = take_in t (Watch.changed watch)

(* What was saved while nobody looked is a save like any other. *)
let go_on_from t (rules, others) =
  go_live ~known:rules t;
  if t.live = None then () else (t.is_unproven <- true; take_in t others)

(* ---- the agents ---- *)

(* A tool that says it has ended has saved before it said so, and the kernel tells of a save before the write returns. So what is asked is looked for first and what was
   saved after that, and nobody is told that nothing came of a save that is not known yet. A tool that begins is known before what it saves. *)
let listen t look =
  let { desk; door; _ } = t.agents in
  let requests = Door.requests door in
  if requests <> [] then t.needed <- now ();
  let begins, others = List.partition (function Desk.Began _, _ -> true | _ -> false) requests in
  let ask = List.iter (fun (request, who) -> Desk.ask desk ~now:(now ()) request who) in
  ask begins;
  look ();
  ask others;
  Desk.forget desk (Door.is_gone door)

let answer t =
  let { desk; door; journal } = t.agents in
  List.iter (fun (who, text) -> Door.answer door who text) (Desk.answers desk ~is_deciding:(t.untold <> None) ~errors:(Journal.errors_after journal))

(* ---- the loop ---- *)

(* what takes its time: the first start from its first moment on, anything after it once it has taken a second *)
let work t : Ui.work option =
  let unknown = Fun.const None and steps () = Dune_progress.steps t.progress in
  match t.build, t.live with
  | Some _, None -> Some { what = "building"; since = Ui.began t.ui; steps }
  | Some _, Some _ when t.is_wanted && now () -. t.since > 1. -> Some { what = "building"; since = t.since; steps }
  | _, Some live when (not t.is_ready) && Live.is_working live ->
    let steps () = let finished, known = Warm.steps (Live.warm live) in Some { Dune_progress.finished; known } in
    Some { what = "compiling"; since = Ui.began t.ui; steps }
  | _, Some _ when not (t.is_ready || t.is_told_down) -> Some { what = "starting the server"; since = Ui.began t.ui; steps = unknown }
  | _, Some live when Live.is_working live && now () -. t.since > 1. -> Some { what = "compiling"; since = t.since; steps = unknown }
  | _ -> None

let step t watch =
  listen t (fun () -> look_at_files t watch);
  look_after_dune t watch;
  let live = if t.is_lost then None else t.live in
  Option.iter (fun live ->
      try
        (match t.again with Some at when now () >= at && not (Live.is_working live) -> start_server t live | _ -> ());
        List.iter (on_event t live) (Live.step live)
      with why when is_unforeseen why -> lose t why) live;
  look_after_foundation t;
  judge t;
  answer t;
  Ui.working t.ui (work t);
  t.prompt <- (match t.prompt with Some prompt when Prompt.turn prompt = `Closed -> None | prompt -> prompt);
  let of_dune = Option.to_list (Option.bind t.build Dune_build.waiting) and of_live = if t.is_lost then [] else Option.fold ~none:[] ~some:Live.waiting t.live in
  let of_prompt = Option.fold ~none:[] ~some:(fun prompt -> [ Unix.stdin; Prompt.fd prompt ]) t.prompt in
  try ignore (Unix.select ((Watch.ready watch :: of_dune) @ of_live @ of_prompt @ Door.waiting t.agents.door) [] [] 0.2) with Unix.Unix_error (EINTR, _, _) -> ()

let is_ours name =
  match name with
  | "" | "_build" | "_opam" | "node_modules" -> false
  | ".env" -> true
  | _ -> name.[0] <> '.'

let start_esbuild socket = Unix.create_process Sys.executable_name [| Sys.executable_name; "__esbuild-worker"; socket |] Unix.stdin Unix.stderr Unix.stderr

let run ~ui ?port ?(until_idle = false) ?console (app : App.t) =
  let refuse why = Ui.working ui None; prerr_endline ("fennec dev: " ^ why); exit 1 in
  let where = match Paw.Listener.of_env ~dev:true with Ok where -> where | Error why -> refuse why in
  let root = app.root in
  Sys.chdir root;
  Build_dir.export ~root;
  let debug = Build_dir.(profile () = dev_loop_profile ~debug:true) in
  let own = root / "_build" / (if debug then "loop-debug.noindex" else "loop.noindex") in
  let port = match port with Some port -> port | None -> Home_port.choose ~is_free:(is_free where) ~is_anothers:(Port.is_another_projects ~exe:(App.server app)) ~root in
  (* an exception says where it was raised, unless the developer has settings of their own *)
  if debug && Sys.getenv_opt "OCAMLRUNPARAM" = None && Sys.getenv_opt "CAMLRUNPARAM" = None then Unix.putenv "OCAMLRUNPARAM" "b";
  (* Ours is on record from the start, and the file goes when everything else has: a [fennec dev] that comes after this one ends it by this and waits for the file to be gone. *)
  let pidfile = Pidfile.path_for ~root in
  Ending.add (fun () -> Sys.remove pidfile);
  Ending.add Command.stop_all;
  let temporary name = Fennec_console.Paths.temporary (Printf.sprintf "%s-%d.sock" name (Unix.getpid ())) in
  let agents =
    let path = temporary "fennec-agents" in
    let door = Door.open_ path in
    Ending.add (fun () -> Sys.remove path);
    { journal = Journal.start ~port ~door:path ~root (); desk = Desk.create ~about:(Printf.sprintf "the app runs at http://%s:%d" (Paw.Listener.host where) port); door }
  in
  (* The rules of dune that make a script or a sheet hand it to this one. Nobody waits for it: what is made before it answers is made without. *)
  let esbuild = temporary "fennec-esb" in
  let esbuild_pid = start_esbuild esbuild in
  Ending.add (fun () -> (try Unix.kill esbuild_pid Sys.sigterm with Unix.Unix_error _ -> ()); Sys.remove esbuild);
  Unix.putenv Wire.env_esbuild_worker esbuild;
  let record_pids ~dune ~server = Pidfile.record pidfile ([ Unix.getpid (); esbuild_pid ] @ Option.to_list dune @ Option.to_list server) in
  record_pids ~dune:None ~server:None;
  (* before anything is read: a save from here on is heard of *)
  let watch = Watch.start ~root ~is_ours in
  let settings = Dot_env.read ~home:app.home in
  List.iter (Ui.notice ui Warn) (Dot_env.mistakes settings);
  Dev_db.said_by (Dot_env.for_app settings);
  Dev_db.ensure_dev ~root ~base_port:port ();
  Dev_secret.ensure ~root ();
  if Version_skew.concerns ~root ~dirs:[ app.folder ] () then Option.iter (Ui.notice ui Warn) (Version_skew.check ~root ());
  Ui.meanwhile ui "building";
  let is_distrusted = Dune_build.distrust ~root in
  if is_distrusted then Ui.notice ui Info "dune was killed before it had saved what it built — building everything again";
  let left = if is_distrusted then None else Left_off.find ~root ~folder:app.folder ~files:(Watch.files watch) in
  if left = None then (match Stale_copies.heal ~flags:(Build_dir.profile_flag ()) ~root ~context:(Build_dir.context_dir ~root) [ app.folder ] with
   | [] -> ()
   | healed -> Ui.notice ui Warn (Stale_copies.notice healed));
  Command.while_waiting ignore;
  let control = temporary "fennec-lr" in
  Ending.add (fun () -> Sys.remove control);
  let dune = Filename.dirname (Build_dir.context_dir ~root) in
  let home = if app.folder = "." then "" else app.folder in
  let places : Side.places = { root; home; dune; own; rules = Build_dir.describe_dir ~root; fennec = Sys.executable_name } in
  let is_new = left = None && First_start.is_due places ~files:(List.map fst (Watch.files watch)) in
  let is_updated = (not is_new) && left = None && Compiled_with.is_another ~root ~folder:app.folder in
  if is_updated then Ui.notice ui Info "Fennec or a package is another one than before — compiling the app with it";
  let t =
    { ui; app; port; where; places; control; gateway = Printf.sprintf "http://%s:%d" (Paw.Listener.host where) port; watched = (if home = "" then Filename.basename root else home); agents;
      tell_of_debug = lazy (if not debug then Ui.notice ui Info "`fennec dev --debug` says where an exception was raised");
      record_pids; progress = Dune_progress.of_build_dir dune; limiter = Crash_limiter.create (); misfit = Misfit.create (); live = None; settings; layout = Side.stamp (app.home / App_dune.path);
      prompt = Option.bind console (Prompt.start ui ~root ~settings:(Dot_env.for_app settings)); build = None; is_out_of_date = false; building = []; begins_itself = is_new || is_updated; is_new; lacking = []; updated = None; looked = 0.; program = Side.stamp Sys.executable_name; remembered = None; is_first_served = false; is_unproven = false; seen = Hashtbl.create 16; unbuilt = []; is_lost = false; lost_with = 0.; is_wanted = left = None; not_before = 0.; was_wrong = false;
      untold = None; since = now (); needed = now (); ports = []; have = []; is_blocked = false; server = None; started = 0.; is_ready = false; is_told_down = false; again = None; words = []; heard = [] }
  in
  (* the last thing that is started is the first to end *)
  Ending.add (fun () -> Option.iter Live.close t.live);
  let rec finish build = if Dune_build.ended build = None then (Unix.sleepf 0.005; finish build) in
  Ending.add (fun () -> Option.iter (fun build -> Dune_build.stop build; finish build) t.build);
  Ending.add (fun () -> emit t Stopped);
  Ending.add (fun () -> Ui.working ui (Some { what = "stopping"; since = now (); steps = Fun.const None }));
  Option.iter (go_on_from t) left;
  let rec loop () =
    if until_idle && On_demand.is_over ~last:t.needed ~now:(now ()) then (Ui.notice ui Info "nobody has needed it for an hour"; Ending.now ());
    (try step t watch with
     | wrong when is_unforeseen wrong -> Ui.notice ui Error ("fennec dev: " ^ Printexc.to_string wrong); Unix.sleepf 0.1);
    loop ()
  in
  loop ()
