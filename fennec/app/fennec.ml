(* Fennec — the userland facade over the Paw/Endpoint/Server core. It owns the
   operational plumbing that's identical in every app: the Eio entry point, the
   dev/prod web-root flip (disk vs embedded), dev livereload (the websocket paw +
   a dev control socket the CLI pings), and starting the server. Userland writes
   endpoints as paw pipelines and hands them to [serve].

   Paw is the HTTP foundation Fennec builds on, and Fennec's dune (re_export)s it: an app
   names [Paw.Conn]/[Paw.Endpoint]/[Paw.Http]/[Paw.Logger]/… DIRECTLY (open Paw), with no
   pass-through proxy. *)

open Paw
module Dev_proto = Fennec_host.Dev_proto
module Settings = Fennec_host.Settings
module Livereload = Fennec_host.Livereload

module Tls = Paw.Tls_termination (* in-process HTTPS termination: load a cert+key, pass to serve ~tls *)
module Acme = Paw.Acme (* automatic HTTPS (Let's Encrypt): serve ~acme:(Acme.auto ~email ()) *)
module Accounts = Fennec_accounts.Accounts
module Mail = Fennec_mail (* outbound email: one MAIL_URL knob (unset ⇒ logged to stdout in dev) *)
module Pulse = Fennec_pulse_app (* the server's data layer: publish, Schedule, Files, transactions *)
module Pwa = Fennec_pwa (* an app that can be installed and works offline *)
module Sift = Sift (* the shape language — for hand-written codecs + the resource/form signatures *)

(* The presentation layer — Fur. ONE namespace ([open Fennec.Fur]) for everything that turns data
   into what a client sees: components & signals (live SPA, isomorphic core), standalone [Page]s
   (an isomorphic view + a server conn block + the page's own jsoo bundle), and server-rendered HTML
   via [Handler]. Typed HTTP input is [Form]/[Action]; JSON APIs are hand-built with [Respond].
   Includes the isomorphic Fur core, so [h]/[text]/[signal]/[document] are all here too. *)
module Fur = struct
  include Fur (* core: h, text, frag, node, attr, class_, on, document, to_html, signal, get, set, … *)

  module Handler = Fennec_web.Handler (* components as answers, redirect/flash/csrf, and [serve] of a file with a [load] *)
  module Form = Fennec_web.Form (* typed form/query INPUT over the Sift model, and [serve] of a file with a [submit] *)
  module Action = Fennec_web.Action (* typed path/query scalars + JSON-body decode *)
  module Respond = Fennec_web.Respond (* JSON output building blocks (hand-built APIs) *)
end

module Document = Fennec_web.Document
module Web_app = Web_app
module Of_files = Of_files
module Migration = Fennec_pulse_workflow.Migration
module Who = Who

module Web_root = Web_root
module Translations = Fennec_translations
module Private = Private
module Texts = Texts

let endpoint = App_endpoint.make

(* Fur.csrf_field reads the token of the request being rendered — through the Csrf paw when the
   endpoint runs one (None otherwise: the field renders empty). *)
let () = Fur.Csrf.set_provider (fun () -> Option.bind (Conn.current ()) Paw.Csrf.token_opt)

(* Fur.flash takes the flash a redirect left in the session of the request being rendered — the page
   it lands on shows it, whether a live page or a form page, and it is gone after *)
let () = Fur.Flash.set_provider (fun key -> Option.bind (Conn.current ()) (fun c -> snd (Fennec_web.Handler.take c key)))

let is_dev = Web_root.is_dev
let is_test () = is_dev && (Sys.getenv_opt Dev_proto.env_test = Some "1" || Sys.getenv_opt "HUNT_RUNNING" <> None)

let%test "a test knows that it is one" = is_test ()

let setting = Settings.setting
let setting_as = Settings.setting_as
let setting_opt = Settings.setting_opt
let secret = Settings.secret

(* Structured-concurrency helpers for handlers. A handler runs inside an Eio fiber, so it
   can fan out concurrent work (parallel DB queries / HTTP calls): the sub-fibers overlap
   their waits, and if the request's deadline fires or the client goes away, the whole tree
   is cancelled together. No threads, no manual cancellation tokens. *)

(* run thunks concurrently, returning their results in order *)
let parallel (thunks : (unit -> 'a) list) : 'a list =
  let out = Array.make (List.length thunks) None in
  Eio.Fiber.all (List.mapi (fun i t () -> out.(i) <- Some (t ())) thunks);
  Array.to_list out |> List.map Option.get

(* run two thunks (of different types) concurrently *)
let both (f : unit -> 'a) (g : unit -> 'b) : 'a * 'b =
  let a = ref None and b = ref None in
  Eio.Fiber.both (fun () -> a := Some (f ())) (fun () -> b := Some (g ()));
  (Option.get !a, Option.get !b)

(* The dev control socket. The CLI owns ALL filesystem watching (it's the one
   process that links the native fs-event watcher); the framework watches nothing.
   When a served asset's content changes, the CLI connects to this unix-domain
   socket — its path is handed in via [FENNEC_LIVERELOAD] — and sends one line:
   "css" (stylesheet hot-swap) or anything else (full reload). We relay that to
   every connected browser. Loopback by nature (a unix socket), dev-only, and
   absent in prod. [reuse_addr] clears a stale socket from a prior run; Eio removes
   the path again when the switch finishes. *)
let dev_control ~sw ~net (lr : Livereload.t) : unit =
  match Sys.getenv_opt Dev_proto.env_livereload with
  | None | Some "" -> ()
  | Some path -> (
    match try Some (Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net (`Unix path)) with _ -> None with
    | None -> () (* couldn't bind (e.g. path too long): CSS hot-swap is lost, but
                    backend reload via the reconnect loop still works *)
    | Some socket ->
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Eio.Net.run_server socket
            (fun flow _addr ->
              let r = Eio.Buf_read.of_flow flow ~max_size:4096 in
              match try Some (String.trim (Eio.Buf_read.line r)) with _ -> None with
              | Some "css" -> Livereload.broadcast lr "css"
              | Some f when f = Dev_proto.release_frame -> Livereload.release lr
              | Some f when Dev_proto.starts_with f Dev_proto.patch_frame ->
                let file = String.sub f (String.length Dev_proto.patch_frame) (String.length f - String.length Dev_proto.patch_frame) in
                Livereload.release lr ?patch:(match In_channel.with_open_bin file In_channel.input_all with patch -> Some (Dev_proto.patch_frame ^ patch) | exception Sys_error _ -> None)
              | Some _ -> Livereload.broadcast lr "reload"
              | None -> ())
            ~on_error:(fun _ -> ())))

(* Serve a list of endpoints, blocking. In dev, a livereload paw is prepended to
   every endpoint and a dev control socket is opened for the CLI to ping on a
   client edit (the framework itself watches nothing). Owns Eio + the lifecycle. *)
(* exactly one place starts the server. Many modules may LINK fennec, but a second [serve]
   call (a stray entrypoint in a library, a copy-pasted main) is a bug — fail loudly rather
   than half-start a second server. This is the runtime counterpart to the CLI's discovery,
   which finds the single [serve] site. *)
let started = Atomic.make false

(* ── the dev-only console seam ────────────────────────────────────────────────────────────────────
   The console eval engine ({!Fennec_console_engine}) links [compiler-libs.toplevel], so it must stay
   out of the prod binary. It registers itself HERE — a hook the dev byte build's engine sets at load
   time and the prod native build simply never has — so [serve] starts the REPL without [fennec]'s core
   ever referencing the compiler. Same shape as {!Mail.set_dev_capture}. The engine reads its unix-socket
   path from the environment ([FENNEC_CONSOLE_SOCK]); with none set it stays idle, so a server not
   launched by the fennec tooling never opens a console. *)
type console_start =
  sw:Eio.Switch.t ->
  net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  sleep:(float -> unit) ->
  endpoints:Endpoint.t list ->
  unit

let console_hook : console_start option ref = ref None
let set_console_hook f = console_hook := Some f

(* [FENNEC_CONSOLE=1] turns [serve] into a pure console: boot the runtime, run the eval engine, block —
   no HTTP listener. The user's [server.ml] is unchanged; [fennec console] sets the flag. *)
let console_mode () =
  match Sys.getenv_opt Dev_proto.env_console with Some ("1" | "on" | "true" | "yes") -> true | _ -> false

(* Boot the full data-layer runtime and hand [env]/[sw] to [f]: own Eio, install the ambient switch
   (mongo/burrow), bind the mail + accounts-HTTPS transports, build the accounts store, warm the SSR
   data registry, and arm the dev-supervisor self-exit watch. Shared VERBATIM by the HTTP server ([serve])
   and the console (no HTTP) so the REPL boots byte-for-byte like the running app — same backend, same
   accounts, same ambient switch. The boot order is load-bearing: the ambient switch is installed before
   accounts so collections open by name; see the per-step notes that lived in [serve]. *)
(* Password key stretching (0.1–0.5 s of pure CPU per sign-in / sign-up) runs on a worker-domain pool,
   never on a request domain — inline, one sign-in stalls every connection that domain serves; a burst
   stalls the server. The pool is STARTED BY THE FIRST HASH: an app that never hashes spawns no domain.
   A switch is domain-bound, so the pool is created by a daemon fiber on the main domain, woken through
   a promise (domain-safe) by whichever request domain hashes first. [weight:1.0]: each stretch holds a
   whole worker. *)
let install_hash_pool ~sw ~domain_mgr =
  let wanted, want = Eio.Promise.create () in
  let pool, set_pool = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Promise.await wanted;
      let domain_count = min 4 (max 1 (Domain.recommended_domain_count () / 2)) in
      Eio.Promise.resolve set_pool (Eio.Executor_pool.create ~sw ~domain_count domain_mgr);
      `Stop_daemon);
  let requested = Atomic.make false in
  Accounts.Password.set_runner (fun stretch ->
      if not (Atomic.exchange requested true) then Eio.Promise.resolve want ();
      (* a caller outside any Eio fiber (a systhread, a library's own thread) cannot await: inline *)
      try Eio.Executor_pool.submit_exn (Eio.Promise.await pool) ~weight:1.0 stretch with Effect.Unhandled _ -> stretch ());
  (* the pool dies with [sw]: never leave a runner pointing at it *)
  Eio.Switch.on_release sw (fun () -> Accounts.Password.set_runner (fun stretch -> stretch ()))

let%test "a password hash runs off the calling domain: its other fibers keep running; outside Eio it runs inline [budget 1500ms: one real 600k stretch]" =
  let off_domain =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    install_hash_pool ~sw ~domain_mgr:(Eio.Stdenv.domain_mgr env);
    let clock = Eio.Stdenv.clock env in
    let ticks = ref 0 in
    let hashed =
      Eio.Fiber.first
        (fun () -> Some ((Accounts.Password.hasher ()).hash ~password:"pw"))
        (fun () -> while true do incr ticks; Eio.Time.sleep clock 0.001 done; None)
    in
    (* inline, the stretch would hold this domain for its whole run — not a single tick in between *)
    !ticks >= 3 && match hashed with Some hash -> String.starts_with ~prefix:"pbkdf2-sha256$600000$" hash | None -> false
  in
  (* the runtime is gone: the runner was reset, so a plain caller hashes inline (no dead pool, no effect) *)
  let h = Accounts.Password.hasher ~iterations:1000 () in
  off_domain && h.verify ~password:"pw" ~hash:(h.hash ~password:"pw")

(* the runtime's capabilities, ambient once {!with_runtime} is up — so a method, a workflow, an outbox
   handler or the boot hook reaches the clock and the network without threading them from [serve] *)
let ambient_net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t option ref = ref None
let ambient_clock : float Eio.Time.clock_ty Eio.Resource.t option ref = ref None

let not_running what =
  failwith (Printf.sprintf "Fennec.%s: the runtime is not up — call it from code that runs under Fennec.serve (a method, a workflow, a seed)" what)

let net () = match !ambient_net with Some n -> n | None -> not_running "net"
let clock () = match !ambient_clock with Some clock -> clock | None -> not_running "clock"
let sleep s = match !ambient_clock with Some clock -> Eio.Time.sleep clock s | None -> not_running "sleep"

(* An app does not start on a database that it cannot open. While it is developed there are often only made-up things in it: then it
   also says what to remove. *)
let without_database why files =
  Printf.eprintf "fennec: %s\n%!" why;
  if is_dev then Option.iter (Printf.eprintf "If nothing in it is needed, remove %s: the app then begins with a new one.\n%!") files;
  exit 1

(* What does not work at the start is said in a sentence, and the server does not start. *)
let or_exit boot =
  let refuse why = Printf.eprintf "fennec: %s\n%!" why; exit 1 in
  try boot () with
  | Invalid_argument why | Migration.Stop why -> refuse why
  | Burrow_mongoc.Client.Unreachable { why; _ } -> refuse ("the database does not answer. " ^ why)

let with_runtime (f : env:_ -> sw:Eio.Switch.t -> unit) : unit =
  (* the process CSPRNG, seeded from the OS — before anything (accounts, TLS, an app's own
     [Mirage_crypto_rng.generate]) can ask for randomness; never a userland chore *)
  Mirage_crypto_rng_unix.use_default ();
  (* apply the app's declared Accounts setup (Accounts.declare, if any) BEFORE [Accounts.boot] forces
     the store below *)
  Accounts.start ();
  (* an instance of [fennec test]: its accounts are made up, and gone in a moment. Never in a production build *)
  if is_test () then Atomic.set Accounts.Password.default_iterations 1000;
  Paw.Server.main @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  install_hash_pool ~sw ~domain_mgr:(Eio.Stdenv.domain_mgr env);
  let net = Eio.Stdenv.net env in
  ambient_net := Some (net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t);
  ambient_clock := Some (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t);
  (* install the ambient Eio switch (app + accounts collections open by name — no [sw] threading) and,
     for a burrow:// URL with an authority, front the embedded engine over the MongoDB wire protocol *)
  or_exit (fun () -> try Fennec_data.boot ~sw ~net () with Fennec_data.Unusable { why; files } -> without_database why files);
  (* outbound email transport from MAIL_URL (unset ⇒ dev log), on the server's Eio loop; then bridge Mail
     through the effects outbox, so a send made inside a workflow/reaction is recorded durably and
     delivered exactly-once by the worker (a direct send stays inline) *)
  or_exit (Fennec_mail.boot ~net);
  Mail_outbox.install ();
  (* the ambient outbound-HTTPS transport the Accounts SSO presets use for token-exchange / JWKS calls *)
  Accounts.set_http_transport (Accounts.Http_transport.default ~net ());
  (* eager accounts: build the (memoized) store now so indexes are ensured at boot, not first request *)
  or_exit Accounts.boot;
  (* never outlive the dev supervisor: it passes its pid as FENNEC_DEV_PARENT and we self-exit the moment
     getppid() stops matching it — robust to any reparent target, immune to pid recycling. A 0.25s poll. *)
  (match Option.bind (Sys.getenv_opt Dev_proto.env_dev_parent) int_of_string_opt with
  | Some parent ->
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let clock = Eio.Stdenv.clock env in
        let rec watch () =
          Eio.Time.sleep clock 0.25;
          if Unix.getppid () = parent then watch ()
          else (Printf.eprintf "%s dev supervisor gone — exiting\n%!" Dev_proto.chatter_prefix; exit 0)
        in
        watch ())
  | None -> ());
  f ~env ~sw

(* what the data has to be before anybody is answered, or the program ends and says why *)
let prepare ~env ~accept_newer =
  or_exit @@ fun () ->
  let database = Fennec_pulse_workflow.Seed.look () in
  Migration.at_start ~clock:(Eio.Stdenv.clock env) ~accept_newer;
  Fennec_pulse_workflow.Seed.fill database

(* start the dev-only eval engine if it registered itself (the byte build) and we are in dev — so
   `fennec console` can attach to this live process. A prod build (no engine linked) is a silent no-op,
   and even in dev the engine self-gates on [FENNEC_CONSOLE_SOCK], so this never opens a socket
   unless the fennec tooling asked for one. *)
let start_console_engine ~env ~sw ~endpoints =
  if is_dev then
    match !console_hook with
    | Some start ->
      start ~sw ~net:(Eio.Stdenv.net env) ~sleep:(Eio.Time.sleep (Eio.Stdenv.clock env)) ~endpoints
    | None -> ()

(* A pure console — boot the runtime, run the eval engine, and block; NO HTTP, NO endpoints. This is the
   entry point of a dedicated console build (a byte target that links {!Fennec_console_engine} and whose
   whole [main] is [let () = Fennec.console_run ()]). Because it does NOT call {!serve}, the CLI's server
   discovery ignores it, so adding a console build never disturbs the app's single real server. It boots
   the SAME data layer as [serve] (same backend — the persistent burrow in dev — same accounts), so the
   REPL behaves like the app; with the burrow shared on disk it sees the running server's data too. *)
let console_run () =
  with_runtime @@ fun ~env ~sw ->
  match !console_hook with
  | Some start ->
    prepare ~env ~accept_newer:false;
    start ~sw ~net:(Eio.Stdenv.net env) ~sleep:(Eio.Time.sleep (Eio.Stdenv.clock env)) ~endpoints:[];
    Eio.Fiber.await_cancel ()
  | None ->
    Printf.eprintf "fennec: this console build is missing the engine — link fennec.console.engine\n%!";
    exit 1

(* the endpoints declared anonymous ({!anonymous}), by name — an endpoint value is rebuilt by every
   pipe, its name is what stays *)
let anonymous_names : string list ref = ref []
let anonymous e = anonymous_names := Endpoint.name e :: !anonymous_names; e
let is_anonymous e = List.mem (Endpoint.name e) !anonymous_names

(* said by a workflow, a page, a method: {!App_error} answers it, a form shows it beside its field, a socket gives its code *)
let not_found () = raise Fur.Missing
let forbidden reason = raise (Fur.Forbidden reason)
let invalid ?field reason = raise (Fur.Invalid { field; reason })
let refuse ?(headers = []) ~status why = raise (Fennec_fur_handler.Refusal.Refused { status; headers; why })

module In_reach = struct
  module Accounts = Accounts
  module Mail = Mail
  module Pulse = Pulse
  module Fur = Fur

  let is_dev = is_dev
  let is_test = is_test
  let sleep = sleep
  let net = net
  let clock = clock
  let parallel = parallel
  let both = both
  let not_found = not_found
  let forbidden = forbidden
  let invalid = invalid
  let refuse = refuse
end

(* All that is missing at once, before anything is opened. While it is developed the rest of the app can be worked on without. *)
let stores () = Fennec_pulse_sift.Def.declared () <> [] || Web_app.signs_in ()

let look_at_settings ~checking =
  Settings.opened ();
  match Settings.wrong ~stores:(stores ()) () with
  | [] -> ()
  | several when checking -> Printf.eprintf "fennec: to be said where it runs: %s\n%!" (String.concat "; " several)
  | several when is_dev -> Paw.Setting.tell "%s. Only what needs it fails. For this machine it can stand in the file .env" (String.concat "; " several)
  | several ->
    Printf.eprintf "fennec: it cannot start:\n%s  `%s settings` shows all of them\n%!"
      (String.concat "" (List.map (Printf.sprintf "  %s\n") several))
      (Filename.basename Sys.argv.(0));
    exit 1

let migrate ~accept_newer =
  with_runtime @@ fun ~env ~sw:_ ->
  prepare ~env ~accept_newer;
  Migration.in_the_background ~clock:(Eio.Stdenv.clock env);
  if Migration.is_pending () then exit 1;
  print_endline "The database is up to date.";
  exit 0

let run_by_hand ~dry name =
  with_runtime @@ fun ~env ~sw:_ ->
  match Migration.by_hand ~clock:(Eio.Stdenv.clock env) ~dry name with
  | Ok said -> print_endline said; exit 0
  | Error why -> Printf.eprintf "fennec: %s\n%!" why; exit 1

let serve ?(timeout = 30.0) ?(grace = 8.0) ?(max_conns = 10_000) ?tls ?acme ?guard
    (endpoints : Endpoint.t list) : unit =
  if not (Atomic.compare_and_set started false true) then
    failwith "Fennec.serve: a server is already running in this process — start the server in exactly one place";
  match Operator.asked (List.tl (Array.to_list Sys.argv)) with
  | Say what -> Printf.printf "%s: %s\n%!" (Filename.basename Sys.argv.(0)) what
  | Refuse why -> Printf.eprintf "%s: %s\n%!" (Filename.basename Sys.argv.(0)) why; exit 2
  | Accounts args -> with_runtime @@ fun ~env:_ ~sw:_ -> exit (Accounts_cli.run args)
  | Settings -> let stores = stores () in print_string (Settings.table ~stores ()); if Settings.wrong ~stores () <> [] then exit 1
  | Collections -> print_string Fennec_pulse_sift.Shapes.(to_text (declared ()))
  | Migrate { accept_newer } -> look_at_settings ~checking:false; migrate ~accept_newer
  | Run { migration; dry } -> run_by_hand ~dry migration
  | (Serve _ | Check) as asked ->
  let checking = asked = Check and accept_newer = asked = Serve { accept_newer = true } in
  if checking then Checkup.prepare ();
  look_at_settings ~checking;
  if console_mode () then
    (* a pure console (no HTTP): boot the runtime, run the eval engine, and block on the live switch. *)
    with_runtime @@ fun ~env ~sw ->
    (match !console_hook with
     | Some _ -> prepare ~env ~accept_newer; start_console_engine ~env ~sw ~endpoints; Eio.Fiber.await_cancel ()
     | None ->
       Printf.eprintf "fennec: %s set but the console engine is not linked (a dev-only build feature)\n%!"
         Dev_proto.env_console;
       exit 1)
  else
  let () = match Web_app.unseen () with [] -> () | several -> List.iter (Printf.eprintf "fennec: %s\n%!") several; exit 1 in
  Option.iter (fun ask -> Pulse.guard := ask) guard;
  with_runtime @@ fun ~env ~sw ->
  let net = Eio.Stdenv.net env in
  (* the engine sees the user's declared endpoints (so `Console.routes ()` can list them); start it
     before the route-wiring transforms below so it captures the app as authored, not the paw-wrapped form *)
  start_console_engine ~env ~sw ~endpoints;
  let lr = Livereload.create ~held:(Sys.getenv_opt Dev_proto.env_hold_reload = Some "1") () in
  (* Livereload is a dev convenience; turn it off (FENNEC_DEV_LIVERELOAD=0) for a deterministic e2e. *)
  let livereload_on =
    is_dev && (match Sys.getenv_opt Dev_proto.env_dev_livereload with Some ("0" | "off" | "false" | "no") -> false | _ -> true)
  in
  let endpoints =
    List.map
      (fun e -> Endpoint.prepend (if is_anonymous e then Accounts.anonymous else Accounts.native_paw ()) e)
      endpoints
  in
  let endpoints =
    if livereload_on then List.map (fun e -> Endpoint.prepend (Livereload.paw lr) e) endpoints
    else endpoints
  in
  if livereload_on then dev_control ~sw ~net lr;
  (* the dev mailbox: every mail delivered in dev, readable at /_fennec/mailbox on each endpoint (answered
     before the app's pipeline). Production never installs it — nothing captured, stored or mounted. *)
  let endpoints =
    if is_dev then (Dev_mailbox.install (); List.map (fun e -> Endpoint.prepend Dev_mailbox.paw e) endpoints)
    else endpoints
  in
  (* what an authority gives is ordered once the server listens, for it looks there *)
  let https =
    if checking then None else
    match Paw.Https.choose ~dev:is_dev ~net ~clock:(Eio.Stdenv.clock env) ?tls ?acme endpoints with
    | Ok https -> https
    | Error why -> Printf.eprintf "fennec: %s\n%!" why; exit 1
  in
  (* fail at boot on an ambiguous route table — a (method, exact path) declared twice — rather than
     silently shadowing the second handler at runtime *)
  (match List.concat_map Endpoint.conflicts endpoints with [] -> () | cs -> List.iter (fun c -> Printf.eprintf "fennec: %s\n%!" c) cs; exit 1);
  (* the routing table is the single source of truth for which domains we answer. Build it from the
     endpoints (name + host patterns); an invalid config (clashing domains, two catch-alls, a bad
     pattern, …) fails loudly here — before a seed writes or mails anything — rather than mis-routing. *)
  let router =
    match Paw.Host_router.build (List.map (fun e -> (Endpoint.name e, Endpoint.hosts e, e)) endpoints) with
    | Ok router -> router
    | Error errs ->
      Printf.eprintf "fennec: invalid endpoint configuration —\n%s\n%!" (Paw.Host_router.describe_errors errs);
      exit 1
  in
  (* the app's absolute URLs (Paw.Url), registered before the data is prepared, so a mail of a seed links
     right: in production each endpoint's exact host; in dev the ports the server is about to bind (the
     port plan is deterministic — announce re-registers what actually bound) *)
  if is_dev then Paw.Url.register (Paw.Server.dev_urls ~tls:(Option.is_some https) router)
  else
    Paw.Url.register
      (List.filter_map
         (fun e ->
           List.find_map
             (fun h -> match Paw.Host_pattern.of_string h with Ok (Paw.Host_pattern.Exact d) -> Some d | _ -> None)
             (Endpoint.hosts e)
           |> Option.map (fun d -> (Endpoint.name e, (if Option.is_some https then "https://" else "http://") ^ d)))
         endpoints);
  (match Pulse.mistakes () with [] -> () | several -> List.iter (Printf.eprintf "fennec: %s\n%!") several; exit 1);
  prepare ~env ~accept_newer;
  Eio.Fiber.fork_daemon ~sw (fun () -> Migration.in_the_background ~clock:(Eio.Stdenv.clock env); `Stop_daemon);
  if not checking then begin
  (* start the at-most-once scheduler for any [@cron]/[@every] jobs (a no-op when there are none, and
     only in the HTTP-serving server — never the console). They find the data as it should be. *)
  Fennec_pulse_workflow.Schedule.start ~sw ~clock:(Eio.Stdenv.clock env);
  (* start the effects-outbox delivery worker (a no-op when no effect handler is registered — an app
     with no fire-and-forget effects pays nothing — and only in the HTTP-serving server) *)
  Fennec_pulse_workflow.Outbox.start ~sw ~clock:(Eio.Stdenv.clock env);
  Fennec_pulse_workflow.Always.start ~sw ~clock:(Eio.Stdenv.clock env)
  end;
  (* announce only AFTER the server actually binds (Server.run calls [on_listen] post-listen) — a
     failed bind never prints a misleading "ready" line first. The dev supervisor owns the terminal:
     report named URLs for its banner, else say where it listens. *)
  let looked = ref (0, []) in
  let announce (listening : Places.listening) =
    if checking then Eio.Fiber.fork ~sw (fun () -> looked := Checkup.ask ~net; Unix.kill (Unix.getpid ()) Sys.sigterm);
    if is_dev then Paw.Url.register listening.urls;
    match (if is_dev then Sys.getenv_opt Dev_proto.env_dev_ui else None) with
    | Some ("1" | "on" | "true") -> Printf.eprintf "%s\n%!" (Dev_proto.urls_line listening.urls)
    | _ -> Printf.eprintf "%s %s%s\n%!" Dev_proto.chatter_prefix (Places.in_words listening) (if livereload_on then " (dev: livereload on)" else "")
  in
  (* the sockets that `fennec dev` keeps open from one server to the next; a file descriptor of Unix is its number *)
  let held =
    match Sys.getenv_opt Dev_proto.env_listen_fds with
    | Some held when is_dev -> List.map (fun (port, fd) -> (port, (Obj.magic (fd : int) : Unix.file_descr))) (Dev_proto.parse_listen_fds held)
    | _ -> []
  in
  (* one end for all: no new job from the signal on, and what is left when the last visitor has been answered is for the jobs that run. In
     development the next server is waiting, and does what this one has not. *)
  let clock = Eio.Stdenv.clock env and signalled = ref 0. in
  let on_stop () = signalled := Eio.Time.now clock; Fennec_pulse_workflow.Underway.begin_to_end () in
  match Paw.Server.run ~timeout ~grace ~max_conns ~secret_paths:(Secret_addresses.all ()) ?https ~held ~dev:is_dev ~on_listen:announce ~on_stop ~env router with
  | Ok () when checking ->
    let answered, wrong = !looked in
    List.iter (Printf.eprintf "fennec: %s\n%!") wrong;
    Printf.printf "It starts, %sand ends.\n%!"
      (match (List.length wrong, answered) with
      | 0, 0 -> ""
      | 0, 1 -> "answers for its page, "
      | 0, n -> Printf.sprintf "answers for %d pages, " n
      | failed, n -> Printf.sprintf "fails at %d of %d pages, " failed (failed + n));
    if wrong <> [] then exit 1
  | Ok () -> if not is_dev then Fennec_pulse_workflow.Underway.finish ~clock ~within:(grace -. (Eio.Time.now clock -. !signalled))
  | Error (`Port_in_use port) ->
    Printf.eprintf "%s\n%!" (Dev_proto.port_busy_line port);
    exit Dev_proto.port_in_use_exit
  | Error (`Bad_plan msg) ->
    Printf.eprintf "fennec: %s\n%!" msg;
    exit 1
