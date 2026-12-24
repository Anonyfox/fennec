(* See supervisor.mli. The loop reacts to one {!Dune_watch} event at a time:

     - a successful settle whose backend artifact changed -> restart the server;
     - a successful settle that only touched the web root  -> CSS hot-swap / reload ping;
     - a failed settle -> keep the last good server, print the diagnostics;
     - dune itself exiting -> respawn it;
     - (when idle) the server dying on its own -> rate-limited restart.

   It is TOTAL: every iteration is exception-wrapped, so no syscall, dead child, or parser
   surprise can take the process down. *)

module Dev_proto = Paw.Dev_proto (* the shared CLI<->server wire (env names, stderr line formats, exit code) *)

let ef = Printf.eprintf (* last-resort raw stderr (preflight + the total-loop guard) *)
let now () = Unix.gettimeofday ()
let mtime path = try (Unix.stat path).Unix.st_mtime with _ -> 0.0

(* C-stub loading for directly-spawned bytecode servers (CAML_LD_LIBRARY_PATH) lives in {!Stublibs};
   it is called at SPAWN time (post-build) so the per-lib dll dirs exist to be found. *)

(* ---- child processes ---- *)
(* the server child (spawn, drain, reap, graceful stop) lives in {!Server_proc}; here we only need
   a plain SIGTERM for the OTHER children — dune --watch and the esbuild worker — on shutdown *)
let kill pid = try Unix.kill pid Sys.sigterm with _ -> ()

(* THE supervised server, as a sum type so illegal states are unrepresentable: [Down] (no process,
   hence no dangling pipe and no stale port), or [Up] carrying the live process bundled with the
   facts that belong to THAT instance — [busy_port] (an EADDRINUSE it reported, which therefore
   can't outlive it) and [last_exe] (the artifact mtime it was built from). *)
type running = { proc : Server_proc.t; since : float; mutable busy_port : int option; last_exe : float }
type server = Down | Up of running

(* The console under [--console]: its app is none where it runs for somebody else; [keyboard] is how the terminal was. *)
type console = {
  client : Fennec_console.Console_client.t;
  session : Fennec_console.Repl.t;
  app : Console_app.t option;
  keyboard : Unix.terminal_io option;
  mutable is_old : bool;
}

(* What the agent knows of the server. A green build's verdict is true once the server that it started serves, so it waits for
   that ([On_trial], since when); a server that is down is told once, not with every try ([Told_down]). *)
type standing = Serves | On_trial of Verdict.build_ok * float | Told_down

(* how long a verdict waits for a server that neither serves nor ends *)
let trial = 5.

(* a short, unique unix-socket path in the temp dir (socket paths cap ~100 bytes) *)
let tmp_socket prefix = Fennec_console.Paths.temporary (Printf.sprintf "%s-%d.sock" prefix (Unix.getpid ()))

let start_esbuild_worker socket =
  let exe = Sys.executable_name in
  Unix.create_process exe [| exe; "__esbuild-worker"; socket |] Unix.stdin Unix.stderr Unix.stderr

(* push one frame to the server's dev control socket (best-effort) *)
let ping control_path frame =
  try
    let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with _ -> ())
      (fun () ->
        Unix.connect fd (Unix.ADDR_UNIX control_path);
        let msg = frame ^ "\n" in
        ignore (Unix.write_substring fd msg 0 (String.length msg)))
  with _ -> ()

let run ~ui ?port ?agent_dir ?console:console_program ~targets ~exe ~assets () =
  let refuse why = Ui.working ui None; ef "fennec dev: %s\n" why; exit 1 in
  if not (Sys.file_exists "dune-project") then refuse "run from a dune project root (no dune-project here)";
  let where = match Paw.Listener.of_env ~dev:true with Ok where -> where | Error why -> refuse why in
  (* Per-profile build dir (cargo-style): export DUNE_BUILD_DIR BEFORE any dune runs, so the dev loop's
     `fastdev` artifacts land in their own `_build/fastdev.noindex` and never invalidate `dune build`/`fennec
     test`'s `_build/default` (and vice-versa). The server exe (+ its sibling assets dir) is re-pointed
     to the same root. See {!Build_dir}. *)
  let root = Sys.getcwd () in
  (* boot phase timing (FENNEC_DEV_DEBUG=1) — answers "where do the seconds before READY go" *)
  let boot_t = now () in
  let boot_debug = match Sys.getenv_opt "FENNEC_DEV_DEBUG" with Some ("1" | "on" | "true" | "yes") -> true | _ -> false in
  (* the wall clock is printed too, so an outside probe (an edit script, a browser) can line its own
     timestamps up against the loop's phases *)
  let mark name = if boot_debug then ef "[fennec dev:boot] %-14s +%6.0f ms  @%.3f\n%!" name ((now () -. boot_t) *. 1000.) (now ()) in
  Build_dir.export ~root;
  let exe = Build_dir.retarget ~root exe in
  let debug = Build_dir.(profile () = dev_loop_profile ~debug:true) in
  (* the dev port base: --port if given, else 4000 (the server's own default). Set FENNEC_PORT
     explicitly so the supervisor and server agree, and so the banner can show the gateway URL. *)
  let dev_base = Option.value port ~default:4000 in
  (* OUR pid is on record from the start, and the file goes when everything else has: a `fennec dev` that comes after
     this one ends it by this pid and waits for the file to be gone *)
  let pidfile = Pidfile.path_for ~root in
  Ending.add (fun () -> Sys.remove pidfile);
  Ending.add Command.stop_all;
  let agent = Option.map (fun dir -> Fennec_fastlane.Journal.start ~dir ~port:dev_base ~root ()) agent_dir in

  (* ═══════════ boot: children (esbuild + warm test worker), dune --watch, backend, agent journal ═══════════ *)

  (* the warm esbuild BEFORE dune, so even the first build delegates to it. Nothing waits for it: a bundle that is
     built before it answers is built without, and the next one is warm *)
  let worker_socket = tmp_socket "fennec-esb" in
  let worker_pid = start_esbuild_worker worker_socket in
  Ending.add (fun () -> kill worker_pid; Sys.remove worker_socket);
  Pidfile.record pidfile [ Unix.getpid (); worker_pid ];
  Unix.putenv Dev_proto.env_esbuild_worker worker_socket;
  mark "esbuild-worker";

  (* Unit feedback in the dev loop. Discover colocated inline-test runners plus conventional
     *_test dune test executables under the watched app root, build them as watch targets, then
     run only the executables whose mtimes advanced after each green settle. *)
  let watch_roots =
    let root_of_target target =
      if String.length target > 1 && target.[0] = '@' then
        let body = String.sub target 1 (String.length target - 1) in
        match String.split_on_char '/' body with
        | [] | [ "" ] -> None
        | [ one ] -> Some one
        | parts -> Some (String.concat "/" (List.rev (List.tl (List.rev parts))))
      else Some (Filename.dirname target)
    in
    targets |> List.filter_map root_of_target |> List.filter (fun s -> s <> "." && s <> "")
  in
  (* by name, for the developer: the app's folder, or the project where that is the app *)
  let watched = match watch_roots with [] -> Filename.basename root | app :: _ -> app in
  let dev_tests = Dev_tests.create ~root:(Sys.getcwd ()) ~watch_roots () in

  (* The WARM TEST WORKER: a resident bytecode process that Dynlinks the freshly compiled app objects
     per edit instead of cold-launching a relinked native test exe. It inherits CAML_LD_LIBRARY_PATH for
     its C stubs. If the worker binary isn't present or won't start, [spawn] is None and the dev loop
     silently stays on the cold path (Dev_tests.run_one). *)
  let test_worker = ref None in
  let start_test_worker () =
    Stublibs.ensure ();
    match Test_worker.spawn ~root:(Sys.getcwd ()) () with
    | Some w -> test_worker := Some w; Dev_tests.set_worker dev_tests (Some w)
    | None -> test_worker := None; Dev_tests.set_worker dev_tests None
  in
  let stop_test_worker () =
    (match !test_worker with Some w -> Test_worker.shutdown w | None -> ());
    test_worker := None;
    Dev_tests.set_worker dev_tests None
  in
  (* a framework edit (a trigger OUTSIDE the watched app roots) means the worker's preloaded image is
     stale; restart it so subsequent runs are warm again (a stale worker would otherwise fall back via
     a Dynlink digest mismatch — correct, just cold). Also re-derive chains (the lib graph may shift). *)
  let restart_test_worker () = stop_test_worker (); Dev_tests.invalidate_chains dev_tests; start_test_worker () in
  Ending.add stop_test_worker;
  (* Build the worker in the dev profile NOW — lock-free, before the watch below takes the build lock —
     so its preloaded framework matches, CRC-wise, the app .cma's the watch builds in the SAME profile.
     A profile skew is exactly what makes the worker's Dynlink reject with "interface mismatch on …".
     Best-effort + repo-only: downstream uses the prebuilt fennec-cli worker, and a mismatch there just
     falls back to cold via the worker's load-failed sentinel. (Same default as Dune_watch's profile.) *)
  let described = Dev_tests.start_describe dev_tests in
  Ui.meanwhile ui "building";
  if Dune_watch.distrust () then Ui.notice ui Ui.Info "dune was killed before it had saved what it built — building everything again";
  if Sys.file_exists "cli/dev/worker/fennec_test_worker.ml" then
    ignore (Command.run ([ "dune"; "build" ] @ Build_dir.profile_flag () @ [ "cli/dev/worker/fennec_test_worker.bc" ]));
  mark "worker-build";
  (* before the watch takes the lock: a source dune once copied wrongly would be served wrongly forever *)
  (match Stale_copies.heal ~flags:(Build_dir.profile_flag ()) ~root ~context:(Build_dir.context_dir ~root) (if watch_roots = [] then [ "." ] else watch_roots) with
   | [] -> ()
   | healed -> Ui.notice ui Ui.Warn (Stale_copies.notice healed));
  mark "stale-copies";
  start_test_worker ();
  mark "worker-spawn";
  (* `dune describe` is read now, so the first edit's tests derive their warm chains at once; it ran beside
     the worker's build, in a build dir of its own. Best-effort. *)
  described ();
  mark "describe";
  (* plan the test targets only now: what a runner needs built depends on the worker (warm ⇒ just the
     bytecode objects it loads, never the native runner exe) and on the describe just primed *)
  let initial_test_targets = Dev_tests.targets dev_tests in
  Dev_tests.prime dev_tests;
  let tests_wired = ref (initial_test_targets <> []) in
  let watched_tests = ref initial_test_targets in
  let dw = ref (Dune_watch.start (targets @ initial_test_targets)) in
  (* WAIT for dune --watch to actually exit, don't just signal it: dune holds the build-dir lock and
     only releases it (and leaves a CONSISTENT build dir) once it finishes its current action and
     shuts down. Exiting while it is still winding down would hand the next `fennec dev` a held lock
     and a half-written build dir. [Dune_watch.stop] is SIGTERM → wait → SIGKILL. *)
  Ending.add (fun () -> Dune_watch.stop !dw);
  let dune = Dune_progress.of_build_dir (Filename.dirname (Build_dir.context_dir ~root)) in
  (* settles to DROP: builds Dev_tests asked the watcher for (a native runner after a warm-path
     failure) report as settles with no edit behind them. Reset by any real settle or watcher restart,
     so a stale count can never swallow a genuine one. *)
  let rpc_settles = ref 0 in
  (* restart the watch with the current test plan when it differs (the worker restarted, chains
     re-derived) — e.g. a runner that lost its warm chain needs its native exe in the watch again *)
  let replan_watch () =
    !tests_wired
    && begin
      let fresh = Dev_tests.targets dev_tests in
      fresh <> !watched_tests
      && begin
        watched_tests := fresh;
        Dune_watch.stop !dw;
        dw := Dune_watch.start (targets @ fresh);
        true
      end
    end
  in
  mark "watch-start";
  let control_path = tmp_socket "fennec-lr" in
  Ending.add (fun () -> Sys.remove control_path);
  let mongo = Mongo_rs.ensure_dev ~root:(Sys.getcwd ()) ~base_port:dev_base () in
  Ending.add (fun () -> Option.iter Mongo_rs.stop mongo);
  mark "mongo-backend";
  Dev_secret.ensure ~root:(Sys.getcwd ()) ();
  if Version_skew.concerns ~root ~dirs:watch_roots () then Option.iter (Ui.notice ui Ui.Warn) (Version_skew.check ~root ());
  (* the supervisor owns [Verdict] (shared with the human UI); encode it into the fastlane's generic
     scalar event so the fastlane lib stays free of the verdict type. *)
  (* who broke what: attributed here, in the journal's one writer, from the sessions' pre-edit marks *)
  let ownership = Option.map (fun a -> Fennec_fastlane.Ownership.create ~dir:(Fennec_fastlane.Journal.dir a) ~root) agent in
  (* the module graph dune recorded (its ocamldep [.d] files) — read afresh for a verdict, and only when
     a question needs it: which session's edit an error depends on, which pages an edit reaches *)
  let graph () = lazy (Depgraph.load ~context:(Build_dir.context_dir ~root) ~roots:watch_roots) in
  let classify ?backend triggers =
    let g = graph () in
    (* dune names only a burst's first change ("x changed, and 2 more changes"); the sessions' marks
       name every file they wrote since the last verdict *)
    let written = match ownership with Some o -> List.map (fun f -> f ^ " changed") (Fennec_fastlane.Ownership.pending_files o) | None -> [] in
    Affected.classify ?backend ~dependents:(fun p -> Depgraph.dependents (Lazy.force g) p) (triggers @ written)
  in
  let emit_verdict verdict =
    match agent with
    | None -> ()
    | Some a ->
      let is_dir p = try Sys.is_directory (Filename.concat root p) with _ -> false in
      (* the verdict names what the sessions wrote (dune names only a burst's first change — often just
         the directory); read before attribution below consumes the pending writes *)
      let written = match ownership with Some o -> Fennec_fastlane.Ownership.pending_files o | None -> [] in
      let kind, summary, trigger, ms, fields = Verdict.agent_event (Verdict.with_written ~is_dir ~written verdict) in
      (* a cycle no edit stands behind (listing-only, nothing served, no tests) is tagged, so the
         post-edit hook never mistakes it for an edit's verdict — see {!Verdict.is_churn}; judged on
         dune's own triggers *)
      let kind = if Verdict.is_churn ~is_dir verdict then "churn" else kind in
      let trigger = match trigger with [] -> None | xs -> Some xs in
      (* only a real build verdict attributes (and consumes the writes since the last one): a churn
         cycle, a restart or a crash says nothing about whose edit broke what *)
      let findings =
        match verdict, ownership with
        | (Verdict.Build_ok _ | Verdict.Build_failed _), Some o when kind <> "churn" ->
          let g = graph () in
          Fennec_fastlane.Ownership.attribute ~reads:(fun f -> Depgraph.reads (Lazy.force g) f) o (Verdict.findings verdict)
        | _ -> []
      in
      (match ms with
       | None -> Fennec_fastlane.Journal.emit a ~kind ~summary ?trigger ~fields ~findings ()
       | Some m -> Fennec_fastlane.Journal.emit a ~kind ~summary ?trigger ~ms:(Some m) ~fields ~findings ())
  in
  (* a lightweight "the watcher started rebuilding" marker — agent journal ONLY (never a [Verdict], so
     the human UI is untouched). The post-edit hook uses it to tell a real (possibly slow) build from an
     INERT edit: a building marker ⇒ wait the full timeout for the settle (no one-edit lag); none within
     the grace window ⇒ the edit changed nothing the watcher rebuilds, so the hook returns fast + quiet. *)
  let emit_building () =
    match agent with None -> () | Some a -> (try Fennec_fastlane.Journal.emit a ~kind:"building" ~summary:"building…" () with _ -> ())
  in
  Ending.add (fun () -> emit_verdict Verdict.Stopped);
  let is_ready = ref false in
  let standing = ref Serves in
  let pending_agent_success = ref None in
  let gateway_url = Printf.sprintf "http://%s:%d" (Paw.Listener.host where) dev_base in
  (* FENNEC_DEV_PARENT lets the server watch THIS supervisor and self-exit if we die (even on
     SIGKILL), so it can never be left holding the dev port. FENNEC_DEV_UI asks the server to
     report its named dev URLs (a [fennec:urls] line) so the supervisor owns the clickable URLs. *)
  let dev_env =
    Array.append
      [| Dev_proto.env_mode ^ "=development";
         Dev_proto.env_livereload ^ "=" ^ control_path;
         Dev_proto.env_dev_parent ^ "=" ^ string_of_int (Unix.getpid ());
         Dev_proto.env_dev_ui ^ "=1";
         Dev_proto.env_port ^ "=" ^ string_of_int dev_base |]
      (* with --debug an exception says where it was raised; settings of the developer's own stay as they are *)
      (if debug && Sys.getenv_opt "OCAMLRUNPARAM" = None && Sys.getenv_opt "CAMLRUNPARAM" = None then [| "OCAMLRUNPARAM=b" |] else [||])
  in
  let server = ref Down in
  (* the dev ports, held across restarts once the server has reported them (see {!Held_ports}) *)
  let held = Held_ports.create where in
  Ending.add (fun () -> Held_ports.release_all held);
  Ending.add (fun () -> match !server with Up up -> Server_proc.stop up.proc | Down -> ());
  let known_ports = ref [] in
  (* the overlap restart: the server binary is linked well before the client bundles finish, so the
     new server starts the moment it is whole — mid-build — and boots while the bundles compile. It
     answers at once but holds its livereload greeting ({!Dev_proto.env_hold_reload}); the settle
     releases it, so a browser reloads only onto finished bundles. [early]: the running server was
     started so and is still held. [booted]: it has reported its urls (its control socket listens).
     [release_on_boot]: the build settled before it booted — release it the moment it does. *)
  let early = ref false and booted = ref false and release_on_boot = ref false in
  (* what a server said before it ended: the next try says it again, and it is shown once *)
  let heard = ref [] in
  (* told once: only a server built with -g knows the place *)
  let tell_of_debug =
    let told = ref debug in
    fun () ->
      if not !told then begin
        told := true;
        Ui.notice ui Ui.Info "`fennec dev --debug` says where an exception was raised"
      end
  in
  let assets = Assets.create ~dir:(Filename.concat (Filename.dirname exe) assets) in
  let limiter = Crash_limiter.create () in
  (* set once the developer was told to save: the server is down, and starts again also with a save that changes nothing *)
  let awaited = ref None in
  let await_save () = awaited := Some (Saves.since_now (if watch_roots = [] then [ "." ] else watch_roots)) in
  let dune_exits = ref 0 in
  (* reset to 0 on every good build *)
  (* record OUR pid too, not just the children: a previous `fennec dev` that wasn't shut down
     cleanly would otherwise keep supervising (respawning a server that fights for the port).
     The next run kills it via this pid, and its server then self-exits (getppid), freeing the
     port — so two `fennec dev`s can't coexist and serve a stale build. *)
  let record_pids () =
    let mongo_pid = match mongo with Some t -> Option.to_list (Mongo_rs.pid t) | None -> [] in
    let server_pid = match !server with Up up -> [ Server_proc.pid up.proc ] | Down -> [] in
    let test_worker_pid = match !test_worker with Some w -> [ Test_worker.pid w ] | None -> [] in
    Pidfile.record pidfile
      ([ Unix.getpid (); Dune_watch.pid !dw; worker_pid ] @ test_worker_pid @ mongo_pid @ server_pid)
  in
  let serving () = match !server with Up _ -> true | Down -> false in

  (* ═══════════ reacting to the server child's output ═══════════ *)

  (* the EFFECT of each classified server line ({!Server_proc} does the pure parsing): the dev-URL
     report drives the ready banner; a port-busy line is remembered ON THE INSTANCE so the crash
     handler can reclaim/name the holder; chatter is dropped; anything else is the user's app log. *)
  let on_line : Server_proc.parsed -> unit = function
    | Server_proc.Urls urls ->
      mark "READY (server bound)";
      booted := true;
      if !release_on_boot then (release_on_boot := false; early := false; ping control_path Dev_proto.release_frame);
      known_ports := dev_base :: List.filter_map (fun (_, url) -> Held_ports.port_of_url url) urls;
      (match !server with Up up -> up.busy_port <- None (* it bound — any earlier "port busy" is stale *) | Down -> ());
      Ui.ready ui ~urls ~gateway:gateway_url ~backend:(Mongo_rs.summary ()) ~dir:watched;
      heard := [];
      if not !is_ready then begin
        is_ready := true;
        standing := Serves;
        emit_verdict (Verdict.Ready { url = gateway_url; dir = watched })
      end
      else if !standing = Told_down then begin
        standing := Serves;
        Ui.notice ui Ui.Info "the server is up again";
        emit_verdict Verdict.Server_restart
      end
    | Server_proc.Port_busy p -> ( match !server with Up up -> up.busy_port <- Some p | Down -> ())
    | Server_proc.Http access ->
      Ui.http ui access;
      if access.status = 500 && access.error <> None then tell_of_debug ();
      (* failures ALSO go to the agent's separate runtime-error stream (never events.jsonl) *)
      if Paw.Access.is_error access then (match agent with Some a -> (try Fennec_fastlane.Journal.emit_error a access with _ -> ()) | None -> ())
    | Server_proc.Chatter -> ()
    | Server_proc.App_log line -> (
      match !heard with
      | same :: rest when same = line -> heard := rest
      | _ -> heard := []; Ui.app ui line)
  in
  let drain_server () = match !server with Up up -> Server_proc.drain up.proc ~on_line | Down -> () in

  (* a held dev port is resolved via {!Port}: reclaim a leftover of OUR server (SIGKILL), or name a
     foreign holder. The "is it ours" gate is pure + anchored + unit-tested there (it's a kill). *)
  let reclaim_port port = Port.reclaim ~exe port in
  let foreign_holder port = Port.foreign_holder ~exe port in

  (* ═══════════ server lifecycle: (re)start, then graceful shutdown ═══════════ *)

  let start_or_restart ?(hold = false) label =
    (* don't disturb the running server while the artifact is mid-write; the next settle restarts *)
    if not (Artifact.bytecode_ready exe) then ()
    else (
      (* from the first restart on, the supervisor holds the ports the server reported, so the next
         server ADOPTS them: a reload fired during the restart waits in the backlog, never refused.
         Held BEFORE the stop: the first server bound its ports itself, and the hold joins them (see
         {!Held_ports}) so nothing arriving while it stops is refused; again after, for a platform
         where only a free port can be bound. *)
      if !known_ports <> [] then Held_ports.hold held !known_ports;
      (match !server with Up up -> Server_proc.stop up.proc | Down -> ());
      server := Down;
      if !known_ports <> [] then Held_ports.hold held !known_ports;
      let env =
        if Held_ports.ports held = [] then dev_env
        else Array.append dev_env [| Dev_proto.env_listen_fds ^ "=" ^ Held_ports.env_value held |]
      in
      let env = if hold then Array.append env [| Dev_proto.env_hold_reload ^ "=1" |] else env in
      early := hold;
      booted := false;
      release_on_boot := false;
      (* re-verify after teardown — a new build can begin during [stop] and start rewriting the
         artifact; if so, skip the exec and let the next settle restart on a whole image *)
      if Artifact.bytecode_ready exe then
        match Held_ports.inheritable held (fun () -> Server_proc.start ~exe ~env) with
        | Some proc ->
          mark "server-spawned";
          awaited := None;
          server := Up { proc; since = now (); busy_port = None; last_exe = mtime exe };
          Assets.seed assets;
          (* re-record so the pidfile lists the NEW server pid, not the dead old one we just killed
             — otherwise the next run would SIGKILL whatever now owns that recycled pid *)
          record_pids ();
          label ()
        | None -> Ui.notice ui Ui.Error (Printf.sprintf "could not start the server (%s missing?)" exe); record_pids ())
  in

  (* ═══════════ dev --console: the prompt of the app's console as the bottom line of the feed ═══════════
     The console is its OWN process (the `console` byte target, which links the engine). Defined here, before
     anything ends, for the terminal is given back first. *)
  let console = ref None in
  let teardown_console () =
    Option.iter
      (fun { client; app; keyboard; _ } ->
        Option.iter (fun was -> try Unix.tcsetattr Unix.stdin Unix.TCSANOW was with Unix.Unix_error _ -> ()) keyboard;
        Ui.commit_prompt ui (* drop the prompt line from the live UI *);
        Fennec_console.Console_client.close client;
        Option.iter Console_app.stop app)
      !console;
    console := None
  in
  (* it keeps the code it was started with; that is said once *)
  let tell_old_console () =
    match !console with
    | Some ({ is_old = false; _ } as console) ->
      console.is_old <- true;
      Ui.notice ui Ui.Info "the console still has the code from before this change (Ctrl-D closes it, and `fennec console` opens one with the new code)"
    | Some _ | None -> ()
  in
  Ending.add teardown_console (* restore the terminal (raw → cooked) before anything prints *);
  Ending.add (fun () -> Ui.working ui (Some { what = "stopping"; since = now (); steps = Fun.const None }));
  record_pids ();

  (* a trigger touches the FRAMEWORK (not the watched app) when its path lies outside every app
     watch_root — then the worker's preloaded image is stale and must be restarted. (A trigger string
     looks like "<path> changed"; we test path membership in a watch_root.) *)
  let trigger_under_watch_root trg =
    let path = match String.index_opt trg ' ' with Some i -> String.sub trg 0 i | None -> trg in
    (watch_roots = [] && Filename.is_relative path && not (String.starts_with ~prefix:"../" path))
    || List.exists (fun root -> path = root || (String.length path > String.length root && String.sub path 0 (String.length root + 1) = root ^ "/")) watch_roots
  in
  let framework_changed triggers =
    (* only meaningful while a worker is up; and ignore the test targets themselves *)
    !test_worker <> None && triggers <> [] && not (List.exists trigger_under_watch_root triggers)
  in

  (* ═══════════ build outcomes: a green settle (restart / reload / css / tests) or a failure ═══════════ *)

  (* the settle that ends a cycle in which the server was started early: browsers may reload now *)
  let release_early () =
    if !early then if !booted then (early := false; ping control_path Dev_proto.release_frame) else release_on_boot := true
  in
  (* mid-build: the server binary was relinked and is whole — start it now (held), overlapping its
     boot with the rest of the build. A burst may relink it again; each whole image restarts once. *)
  let start_early () =
    match !server with
    | Up up when Dune_watch.is_building !dw && mtime exe > up.last_exe && Artifact.bytecode_ready exe ->
      mark "early-restart";
      start_or_restart ~hold:true (fun () -> ())
    | _ -> ()
  in

  let has_settled = ref false and testing = ref None in
  (* when the server binary was linked that the last green build was judged with *)
  let judged = ref 0. in
  let on_build_ok triggers dur =
    mark "build-settled";
    (* a [dune] file changed, or no server runs yet and this build has whatever changed before it: maybe a
       new C-stub library, so the next spawn looks for stub dirs again *)
    let is_dune trg = Filename.basename (match String.index_opt trg ' ' with Some i -> String.sub trg 0 i | None -> trg) = "dune" in
    if !server = Down || List.exists is_dune triggers then Stublibs.invalidate ();
    Crash_limiter.reset limiter;
    dune_exits := 0;
    (* a framework edit invalidates the worker's once-linked image: restart it so the next test run is
       warm again (a stale worker would otherwise just fall back via a Dynlink digest mismatch). *)
    if framework_changed triggers then (restart_test_worker (); ignore (replan_watch ()));
    let agent_success = ref None in
    let just_wired_tests = ref false in
    let remember_agent served =
      agent_success :=
        Some
          { Verdict.trigger = triggers;
            served;
            build_ms = dur;
            tests = Verdict.Tests_not_changed;
            affected = classify ~backend:(served = Verdict.Backend_restart) triggers }
    in
    let restarted () =
      (* whatever was told of the server before this one is out of date; the verdict below tells of this one *)
      standing := Serves;
      Ui.rebuilt ui ~trigger:triggers ~ms:dur;
      tell_old_console ();
      remember_agent Verdict.Backend_restart
    in
    (* dune already rolling another build (a still-running edit burst): its artifact is being
       rewritten. Do nothing — the next settle restarts once, on a stable image. Coalesces the
       storm AND dodges a half-written load, with no wait: it's a state check, not a debounce. *)
    let stable = not (Dune_watch.is_building !dw) and before = !judged in
    if stable then judged := mtime exe;
    if not stable then ()
    else if !server = Down && not !is_ready then
      (* the first start: the URL banner ([Ui.ready]) tells of it, when the server reports its ports *)
      if Sys.file_exists exe then start_or_restart (fun () -> ()) else Ui.notice ui Ui.Info "built — waiting for the server binary…"
    else begin
      (match !server with
      | Down -> start_or_restart restarted (* it had crashed *)
      | Up up ->
        if mtime exe > up.last_exe then start_or_restart restarted
        else if up.last_exe > before then begin
          (* it runs on this build's binary already: started mid-build, or by a try after a crash. The bundles are
             finished now — let browsers in, and take the settled assets as the baseline for the next cycle's CSS/JS diff *)
          release_early ();
          Assets.seed assets;
          restarted ()
        end
        else (
          match Assets.poll assets with
          | Assets.Reload ->
            ping control_path "reload";
            Ui.reloaded ui ~trigger:triggers ~ms:dur;
            remember_agent Verdict.Full_reload
          | Assets.Css_only ->
            ping control_path "css";
            Ui.restyled ui ~trigger:triggers ~ms:dur;
            remember_agent Verdict.Css_only
          (* nothing the server cares about changed — but if this green build FIXED a prior error
             (a revert to identical bytes), clear the stuck panel; otherwise stay silent *)
          | Assets.Nothing ->
            Ui.resolved ui ~ms:dur;
            remember_agent Verdict.No_served_change));
      (* after the first successful settle, wire inline test runner targets into the watch so
         dune rebuilds them on every change. Only restart the watcher once (idempotent). *)
      if not !tests_wired then begin
        let test_targets = Dev_tests.targets dev_tests in
        if test_targets <> [] then begin
          tests_wired := true;
          just_wired_tests := true;
          (* restart the watcher with the expanded target list — dune now builds what each runner
             needs (the worker's bytecode objects, or a native exe) alongside the server *)
          watched_tests := test_targets;
          Dune_watch.stop !dw;
          dw := Dune_watch.start (targets @ test_targets);
          record_pids ()
        end
      end;
      (* run inline test runners whose exe mtime advanced since the last settle *)
      let tests =
        testing := Some (now ());
        let ran = Dev_tests.run_changed dev_tests in
        testing := None;
        rpc_settles := !rpc_settles + Dev_tests.take_rpc_settles dev_tests;
        (* a library joined the graph: the watch now builds its objects too (its restart's initial
           build is no edit — drop that settle) *)
        if Dev_tests.take_replan dev_tests && replan_watch () then incr rpc_settles;
        match ran with
        | None -> None
        | Some s ->
          Ui.tested ui ~passed:s.Dev_tests.total_passed ~failed:s.Dev_tests.total_failed
            ~libs:(List.length s.Dev_tests.results) ~ms:s.Dev_tests.ms;
          List.iter (fun (r : Dev_tests.result) ->
            if r.Dev_tests.failed > 0 then
              Ui.notice ui Ui.Warn (Printf.sprintf "test failures in %s:\n%s" r.Dev_tests.lib (String.trim r.Dev_tests.output)))
            s.Dev_tests.results;
          Some s
      in
      if !just_wired_tests then pending_agent_success := !agent_success
      else
      let agent_success =
        match (!pending_agent_success, tests) with
        | Some pending, Some _ ->
          pending_agent_success := None;
          Some pending
        | Some pending, None ->
          (* Do not strand a hook if the follow-up settle after wiring tests did not produce
             a changed runner. It is still the completed green verdict for the edit. *)
          pending_agent_success := None;
          Some pending
        | None, _ -> !agent_success
      in
      Option.iter
        (fun (build : Verdict.build_ok) ->
          let tests =
            match (!standing, Verdict.tests_of_summary tests) with
            (* the verdict that this one takes the place of was not told, and its tests did not run again *)
            | On_trial ({ tests = Tests_failed _ as failed; _ }, _), Verdict.Tests_not_changed -> failed
            | _, tests -> tests
          in
          let build = { build with tests } in
          if build.served = Verdict.No_served_change then emit_verdict (Verdict.Build_ok build) else standing := On_trial (build, now ()))
        agent_success
    end
  in

  let on_build_failed _n triggers messages =
    pending_agent_success := None;
    (* the verdict on the build before is out of date *)
    (match !standing with On_trial _ -> standing := Serves | Serves | Told_down -> ());
    (* a library the watch still builds for a test was deleted (or renamed): dune can't build the
       target the plan names, and every edit would fail the same way until a restart. That is not the
       app's error: re-read the library graph and re-plan — the restarted watch's first build is the
       edit's real verdict. *)
    if !tests_wired && Dune_watch.find_sub messages "Don't know how to build" <> None
       && (Dev_tests.refresh dev_tests; replan_watch ())
    then Ui.notice ui Ui.Info "the library graph changed — re-planned the watch"
    else begin
    Ui.failed ui ~raw:messages ~trigger:triggers ~serving:(serving ());
    emit_verdict
      (Verdict.Build_failed
         { trigger = triggers;
           diagnostics = Diagnostics.parse messages;
           raw = messages;
           last_good_serving = serving ();
           affected = classify triggers })
    end
  in

  (* ═══════════ failure recovery: watcher exit, code crash, a held dev port ═══════════ *)

  let why_dune_ended = ref [] in
  let on_dune_exit () =
    incr dune_exits;
    let said = Dune_watch.last_words !dw in
    let because = if said = [] then "" else ":\n" ^ String.concat "\n" said in
    let is_news = said <> !why_dune_ended in
    why_dune_ended := said;
    (* a healthy dune --watch never exits on its own; if it keeps dying, the build environment is
       broken and respawning every 0.5s would just spin and spam. Give up cleanly after a few. *)
    if !dune_exits > 5 then (
      Ui.notice ui Ui.Error ("dune --watch keeps exiting — fix the build environment, then restart `fennec dev`" ^ because);
      emit_verdict (Verdict.Watcher_exit said);
      Ending.now ~code:1 ())
    else (
      Ui.notice ui Ui.Warn ("dune watcher exited — restarting" ^ if is_news then because else "");
      emit_verdict (Verdict.Watcher_restart said);
      Command.sleep 0.5;
      rpc_settles := 0;
      watched_tests := (if !tests_wired then Dev_tests.targets dev_tests else []);
      dw := Dune_watch.start (targets @ !watched_tests);
      record_pids ())
  in

  let tell_down crash =
    (match !standing with
     | On_trial (build, _) -> emit_verdict (Verdict.Build_ok { build with served = Backend_crash crash })
     | Serves -> emit_verdict (Verdict.Server_crash crash)
     | Told_down -> ());
    standing := Told_down
  in
  (* a code crash (not a port conflict): rate-limit restarts so a crash-loop doesn't spin *)
  let on_code_crash proc status =
    heard := Server_proc.said proc;
    (* started before its build was done: the settle starts it again, and knows whose edit it was *)
    if !booted || not (Dune_watch.is_building !dw) then begin
      let ending = Server_proc.ending status in
      let news = !standing <> Told_down in
      tell_down { Verdict.ending; said = !heard };
      match Crash_limiter.record limiter ~now:(now ()) () with
      | Crash_limiter.Give_up ->
        Ui.notice ui Ui.Error "the server does not stay up — fix the error and save to start it again";
        await_save ()
      | Crash_limiter.Retry backoff ->
        if news then begin
          Ui.notice ui Ui.Warn (Printf.sprintf "the server %s — trying again" ending);
          if List.exists (String.starts_with ~prefix:"Fatal error: exception") !heard then tell_of_debug ()
        end;
        Command.sleep backoff;
        start_or_restart (fun () -> ())
    end
  in
  let on_server_crash up status =
    let port_busy = status = Unix.WEXITED Dev_proto.port_in_use_exit in
    (* the crashed child was already reaped by [Server_proc.reap] in [check_server] (it returned this
       [status]); just close its pipe and drop to [Down] — no second waitpid on an already-reaped
       pid. We read [up.busy_port] from the crashed instance we were handed, so it can't be stale. *)
    Server_proc.close up.proc;
    server := Down;
    if not port_busy then on_code_crash up.proc status
    else
      (* a held dev port: resolve it DECISIVELY on the FIRST failure. (A rate-limited retry loop
         is wrong here — it's slow, and under load the crashes can span the limiter's window so it
         never gives up, leaving the dev with a silent forever-retry instead of an answer.) *)
      match up.busy_port with
      | None -> on_code_crash up.proc status (* never parsed the port — treat as a generic crash *)
      | Some p ->
        if reclaim_port p then (
          (* it was a LEFTOVER of our own server — killed it, take the port now *)
          Command.sleep 0.15;
          start_or_restart (fun () -> Ui.notice ui Ui.Warn (Printf.sprintf "cleared a leftover dev server on :%d — restarted" p)))
        else (
          match foreign_holder p with
          | Some (pid, cmd) ->
            (* held by something that isn't ours: retrying can't help — name it + a one-command fix *)
            let short = if String.length cmd > 60 then String.sub cmd 0 57 ^ "…" else cmd in
            Ui.notice ui Ui.Error (Printf.sprintf "port %d is held by another process — pid %d: %s" p pid short);
            Ui.notice ui Ui.Error (Printf.sprintf "free it with:  kill %d   (then save any file to retry)" pid);
            await_save ();
            tell_down { ending = Printf.sprintf "found port %d held by another process (pid %d: %s)" p pid short; said = [] }
          | None ->
            (* nobody's holding it this instant (a transient blip): a rate-limited retry is right *)
            (match Crash_limiter.record limiter ~now:(now ()) ~flat:true () with
            | Crash_limiter.Give_up ->
              Ui.notice ui Ui.Error "the dev port is in use — free it and save any file to retry";
              await_save ()
            | Crash_limiter.Retry backoff -> Command.sleep backoff; start_or_restart (fun () -> Ui.notice ui Ui.Warn "port freed — restarted")))
  in

  (* ═══════════ the loop: drain → check the child → poll the watcher → handle (total) ═══════════ *)

  let dispatch_settle outcome triggers duration_ms messages =
    has_settled := true;
    Dune_progress.close dune;
    (* the saves up to now are in this build *)
    if !awaited <> None then await_save ();
    match outcome with
    | Dune_watch.Ok -> on_build_ok triggers duration_ms
    | Dune_watch.Errors n -> on_build_failed n triggers messages
  in
  let handle = function
    | Dune_watch.Build_started -> heard := []; emit_building ()
    (* a build WE asked the watcher for (no edit behind it): not a cycle — drop it *)
    | Dune_watch.Settled_build { triggers = []; _ } when !rpc_settles > 0 -> decr rpc_settles
    | Dune_watch.Settled_build { outcome; triggers; duration_ms; messages } ->
      (* a real cycle supersedes any outstanding drop count (the burst collapse may have eaten it) *)
      if triggers <> [] then rpc_settles := 0;
      dispatch_settle outcome triggers duration_ms messages
    | Dune_watch.Exited -> on_dune_exit ()
  in
  (* collapse to the NEWEST buffered event (zero wait): a burst yields many settles; act on the
     latest only, restarting once on the final state instead of racing dune's in-flight builds.
     STOP at Exited — once the watcher is dead, poll returns Exited on every call (eof is sticky),
     so draining without this guard spins forever at 100% CPU. *)
  let rec newest ev = match ev with
    | Dune_watch.Exited -> ev (* nothing newer than death *)
    | _ -> match (try Dune_watch.poll !dw ~timeout:0. with _ -> None) with Some e -> newest e | None -> ev in
  (* did the server exit on its own? reap it (WNOHANG) and report a crash on the instance. *)
  let check_server () =
    match !server with
    | Down -> ()
    | Up up -> ( match Server_proc.reap up.proc with Some status -> on_server_crash up status | None -> ())
  in
  let open_console app sock =
    match Fennec_console.Console_client.connect sock with
    | exception Unix.Unix_error _ ->
      Ui.notice ui Ui.Warn "--console: could not connect to the app's console";
      Option.iter Console_app.stop app
    | client ->
      let keyboard = try Some (Unix.tcgetattr Unix.stdin) with Unix.Unix_error _ -> None in
      Option.iter
        (fun (was : Unix.terminal_io) ->
          Unix.tcsetattr Unix.stdin Unix.TCSANOW
            { was with c_icanon = false; c_echo = false; c_isig = false; c_icrnl = false; c_ixon = false; c_vmin = 1; c_vtime = 0 })
        keyboard;
      let sink : Fennec_console.Repl.sink =
        { banner = (fun banner -> Ui.notice ui Ui.Info ("console ready · open " ^ String.concat " " banner.opened));
          output = (fun ~is_error:_ text -> List.iter (fun l -> if String.trim l <> "" then Ui.app ui ("  " ^ l)) (String.split_on_char '\n' text));
          prompt = (fun line ~cursor -> Ui.set_prompt ui line ~cursor);
          commit = (fun () -> Ui.commit_prompt ui);
          notice = (fun m -> Ui.notice ui Ui.Info m) }
      in
      let session = Fennec_console.Repl.create ~client ~sink () in
      Fennec_console.Console_client.send client (Console_protocol.Hello { cols = 80 });
      Fennec_console.Repl.render_prompt session;
      console := Some { client; session; app; keyboard; is_old = false }
  in
  (* the console shares the dev server's data on disk, and leaves the endpoint for mongosh to the server *)
  let start_console program =
    let database = Option.map Fennec_console.Paths.without_endpoint (Sys.getenv_opt "MONGO_URL") in
    let sock = Fennec_console.Paths.socket ~root ~db:(Option.value database ~default:"") in
    if Console_app.answers sock then open_console None sock (* a `fennec console` on the same data runs already *)
    else match Console_app.start ?database program ~socket:sock with
      | Ok app -> open_console (Some app) sock
      | Error said ->
        Ui.notice ui Ui.Warn "--console: the app's console did not start";
        List.iter (Ui.app ui) (String.split_on_char '\n' said)
  in
  Option.iter start_console console_program;

  (* when the console is active, wait on stdin + its socket so keystrokes are responsive, then poll
     dune non-blockingly; with no console, the original 0.2s dune-driven wait. *)
  let pump_console () =
    match !console with
    | None -> false
    | Some { session; _ } ->
      (match Fennec_console.Repl.turn session ~wait:0.15 with
       | `Ok -> ()
       | `Interrupt -> Ending.now ()
       | `Quit -> teardown_console (); Ui.notice ui Ui.Info "the console is closed (Ctrl-C ends fennec dev)"
       | `Closed -> teardown_console (); Ui.notice ui Ui.Warn "the console has ended");
      true
  in
  (* what is being done and takes its time: the first start from its first moment on, anything after it once it has taken
     a second *)
  let work () =
    let first what steps = Some { Ui.what; since = Ui.began ui; steps } in
    let later what since steps = if now () -. since > 1. then Some { Ui.what; since; steps } else None in
    let of_dune () = Dune_progress.steps dune and unknown = Fun.const None in
    match Dune_watch.since !dw, !server with
    | Some _, _ when not !has_settled -> first "building" of_dune
    | Some since, _ -> later "building" since of_dune
    | None, Up _ when not !is_ready -> first "starting the server" unknown
    | None, Up up when not !booted -> later "starting the server" up.since unknown
    | None, _ -> Option.bind !testing (fun since -> later "testing" since unknown)
  in
  let judge () =
    match !standing with
    | On_trial (build, _) when !booted ->
      (* not while the next build runs: whoever waits for that one's verdict would take this for it *)
      if not (Dune_watch.is_building !dw) then (standing := Serves; emit_verdict (Verdict.Build_ok build))
    | On_trial (build, since) when now () -. since > trial ->
      standing := Told_down;
      emit_verdict (Verdict.Build_ok { build with served = Backend_slow })
    | Serves | On_trial _ | Told_down -> ()
  in
  let look_after () = drain_server (); judge (); Ui.working ui (work ()) in
  Command.while_waiting look_after (* a test that runs cold keeps no request and no banner waiting *);
  let heed_saves () =
    match !awaited with
    | Some saves when (not (Dune_watch.is_building !dw)) && Saves.again saves -> start_or_restart (fun () -> ())
    | Some _ | None -> ()
  in
  let step () =
    (* drain the server's output BEFORE checking for its exit, so an EADDRINUSE message ("port N
       in use") is parsed into [busy_port] before [on_server_crash] runs and wants it. *)
    look_after (); (* fold in the server's port report + relay its app logs *)
    (* check the server EVERY iteration, not only when the dune poll times out — otherwise a
       server that crashed on boot during an edit burst (steady stream of settles) wouldn't be
       noticed until the burst quieted. *)
    check_server ();
    heed_saves ();
    if pump_console () then (match Dune_watch.poll !dw ~timeout:0.0 with Some ev -> handle (newest ev) | None -> ())
    else begin
      (* wait on dune AND the server together: a server line (its "bound" report, a request) is read
         the moment it is printed, not after the next dune event or the 0.2s tick *)
      let server_fd = match !server with Up up -> Server_proc.output_fd up.proc | Down -> None in
      (* while dune builds, look at the server binary every few ms: it is linked long before the build
         settles, and starting it then overlaps its boot with the client bundles (see [start_early]) *)
      let wait = if Dune_watch.is_building !dw then 0.005 else 0.2 in
      ignore (try Unix.select (Dune_watch.fd !dw :: Option.to_list server_fd) [] [] wait with Unix.Unix_error _ -> ([], [], []));
      drain_server ();
      (match Dune_watch.poll !dw ~timeout:0.0 with Some ev -> handle (newest ev) | None -> ());
      start_early ()
    end
  in
  let rec loop () =
    (try step () with e -> ef "fennec dev: internal error (continuing): %s\n%!" (Printexc.to_string e); Unix.sleepf 0.1);
    loop ()
  in
  loop ()
