(* The dev-time CLI<->server protocol, defined ONCE for both sides.

   `fennec dev` (the CLI supervisor) runs the app server as a child process and talks to it across
   a boundary that is, by nature, untyped: environment variables the CLI sets, and lines the server
   prints to stderr that the CLI parses back. With the literals duplicated across files, a change on
   one side (a renamed prefix, a shifted offset, a tweaked exit code) drifts silently — the most
   visible symptom being the dev URL / "ready" banner quietly never appearing while the server runs
   fine. Centralizing the wire here — names, prefixes, exit code, and typed (de)serializers — makes
   any such change a change to THIS module, and lets the parsers be round-tripped in a test.

   Lives in fennec_core (Stdlib only) so the CLI, the app facade, and the server adapter can all
   reference the one definition. *)

(* ── environment the CLI sets for the server ──────────────────────────────────────────── *)
let env_mode = "FENNEC_ENV" (* "development" | "production" *)
let env_livereload = "FENNEC_LIVERELOAD" (* path of the dev control unix socket the CLI pings *)
let env_hold_reload = "FENNEC_DEV_HOLD_RELOAD" (* the livereload greeting waits for [release_frame] *)
let release_frame = "release"
let env_dev_parent = "FENNEC_DEV_PARENT" (* the supervisor's pid; the server self-exits if it changes *)
let env_dev_ui = "FENNEC_DEV_UI" (* "1" → the server reports its URLs for the CLI's banner *)
let env_dev_livereload = "FENNEC_DEV_LIVERELOAD" (* "0" → serve the dev root but suppress livereload (e2e) *)
let env_esbuild_worker = "FENNEC_ESBUILD_WORKER" (* path of the warm esbuild worker socket *)
let env_console = "FENNEC_CONSOLE" (* "1" → serve boots the runtime + the eval engine, NO HTTP (a pure console) *)
let env_console_sock = "FENNEC_CONSOLE_SOCK" (* path of the console eval unix socket the engine listens on (dev only) *)
let env_console_interfaces = "FENNEC_CONSOLE_INTERFACES" (* the folders whose interfaces the console types a phrase against, parted by colons *)
let env_port = "FENNEC_PORT" (* the base port: dev allocates the block from here; prod listens on it *)
let env_host = "FENNEC_HOST" (* the address it listens at: by itself this machine's own one in dev, every one in prod *)
let env_http_port = "FENNEC_HTTP_PORT" (* with TLS: the port where plain HTTP is answered with the way to https *)
let env_parallelism = "FENNEC_PARALLELISM" (* optional worker-domain (per-core) override; auto by default *)
let env_listen_fds = "FENNEC_LISTEN_FDS" (* "port=fd,…": listening sockets the dev supervisor holds across restarts *)

(* one that is on or off; a word that says neither is told, and not taken for one of both *)
let switch name =
  match Sys.getenv_opt name with
  | None | Some "" -> Ok None
  | Some ("1" | "on" | "true" | "yes") -> Ok (Some true)
  | Some ("0" | "off" | "false" | "no") -> Ok (Some false)
  | Some other -> Error (Printf.sprintf "%s is %S, and it can be 1 or 0" name other)

(* [port=fd,port=fd] — the listening sockets `fennec dev` keeps open across server restarts and hands
   to each new server, so a connection made during a restart waits in the backlog instead of being
   refused. Malformed entries are skipped: the server then binds that port itself. *)
let encode_listen_fds (held : (int * int) list) : string =
  String.concat "," (List.map (fun (port, fd) -> string_of_int port ^ "=" ^ string_of_int fd) held)

let parse_listen_fds (s : string) : (int * int) list =
  String.split_on_char ',' s
  |> List.filter_map (fun tok ->
         match String.index_opt tok '=' with
         | Some i -> (
           match (int_of_string_opt (String.sub tok 0 i), int_of_string_opt (String.sub tok (i + 1) (String.length tok - i - 1))) with
           | Some port, Some fd when port > 0 && fd >= 0 -> Some (port, fd)
           | _ -> None)
         | None -> None)

let%test "listen fds round-trip; junk entries are skipped, not fatal" =
  parse_listen_fds (encode_listen_fds [ (9133, 7); (9134, 8) ]) = [ (9133, 7); (9134, 8) ]
  && parse_listen_fds "9133=7,,x=1,9135=-2,9136" = [ (9133, 7) ]
  && parse_listen_fds "" = []

(* The single dev-vs-production decision. A prod build should just BE prod with no env var to remember,
   so the default comes from how the binary was built, not the environment: `fennec dev` runs the
   BYTECODE server (Sys.backend_type = Bytecode), `fennec release` builds NATIVE (= Native). So bytecode
   ⇒ dev, native ⇒ prod. FENNEC_ENV is an explicit override either way. One home for the rule so the
   facade / server / logger never diverge. (js_of_ocaml is Other _ ⇒ dev, but the client never calls
   this — it is a server-side decision.) [is_dev_for] is the pure core, split out so the decision matrix
   is unit-testable without mutating the process environment.

   The THIRD context — a `fennec test` / `dune runtest` run — is also development, but its runner is
   NATIVE (like a release), so the build alone can't tell test from prod. That is resolved at the right
   layer: hunt sets HUNT_RUNNING before any test body runs. (That is robust to dune running the tests
   through more than one executable, which a name/path heuristic here is not.) *)
let is_dev_for ?(testing = false) ~env_value ~(backend : Sys.backend_type) () : bool =
  match env_value with
  | Some "production" -> false
  | Some "development" -> true
  | Some _ | None -> testing || backend <> Sys.Native

let testing () = match Sys.getenv_opt "HUNT_RUNNING" with Some "" | None -> false | Some _ -> true
let is_dev () : bool = is_dev_for ~testing:(testing ()) ~env_value:(Sys.getenv_opt env_mode) ~backend:Sys.backend_type ()

let%test "no override: a native build defaults to PRODUCTION (a release just works)" =
  is_dev_for ~env_value:None ~backend:Sys.Native () = false

let%test "no override: a bytecode build defaults to development (the dev loop)" =
  is_dev_for ~env_value:None ~backend:Sys.Bytecode () = true

let%test "FENNEC_ENV=development overrides a native build back to dev (and is how a test run reports dev)" =
  is_dev_for ~env_value:(Some "development") ~backend:Sys.Native () = true

let%test "FENNEC_ENV=production overrides a bytecode build to prod" =
  is_dev_for ~env_value:(Some "production") ~backend:Sys.Bytecode () = false

let%test "an unrecognized FENNEC_ENV falls back to the build default (native ⇒ prod)" =
  is_dev_for ~env_value:(Some "staging") ~backend:Sys.Native () = false

let%test "an unrecognized FENNEC_ENV falls back to the build default (bytecode ⇒ dev)" =
  is_dev_for ~env_value:(Some "staging") ~backend:Sys.Bytecode () = true

let%test "js_of_ocaml (Other) is treated as dev" =
  is_dev_for ~env_value:None ~backend:(Sys.Other "js_of_ocaml") () = true

let%test "a test run is development, though its runner is native; FENNEC_ENV still wins" =
  is_dev_for ~testing:true ~env_value:None ~backend:Sys.Native ()
  && not (is_dev_for ~testing:true ~env_value:(Some "production") ~backend:Sys.Native ())

let%test "live: is_dev () is true inside the test runner" = is_dev ()

(* the per-suite target URL `fennec test` sets so each suite hits its own isolated instance.
   hunt's own name for it (Hunt.App.env_url), repeated because a server does not link hunt; fennec/e2e tests
   that the two agree. *)
let env_test_url = "HUNT_URL"
(* the app's forced per-endpoint ports as a `name=url …` map, so a suite can address an endpoint
   BY NAME ([goto ~endpoint:"desk"]) without hand-splicing a virtual host. The CLI captures the
   server's own [urls_line] report and re-encodes it here (no prefix), as
   Hunt.App.env_endpoints expects; fennec/e2e tests that the two agree. *)
let env_test_endpoints = "HUNT_ENDPOINTS"

(* the System-cut harness contract: `fennec test system` SETS these, a System suite READS them
   (via Fennec_e2e) so a suite never hand-rolls getenv for the fennec binary, the app dir to run
   `fennec dev` in, the built server (leftover-reclaim), or the workspace root. *)
let env_test_bin = "FENNEC_BIN"             (* the fennec under test (the orchestrating binary) *)
let env_test_app_dir = "FENNEC_APP_DIR"     (* the project to run `fennec dev` in *)
let env_test_server_bc = "FENNEC_SERVER_BC" (* the built server bytecode *)
let env_quick_hash = "FENNEC_QUICK_HASH"
let env_test_root = "FENNEC_ROOT"           (* the dune workspace root *)

(* ── exit code (server → CLI, out of band) ────────────────────────────────────────────── *)

(* the server exits with THIS distinct code when it can't bind its port, so the supervisor can tell
   a port conflict (self-heal: reclaim a leftover / name a foreign holder) from a generic crash
   (rate-limited restart). A bare process status carries no other channel for "why", hence a code. *)
let port_in_use_exit = 98

(* ── stderr line protocol (server → CLI) ──────────────────────────────────────────────── *)
let urls_prefix = "[fennec:urls]"
let port_busy_prefix = "fennec: port "
let chatter_prefix = "[fennec]" (* the server's own human chatter; the CLI suppresses it (its UI says it better) *)
let http_prefix = "[fennec:http]" (* a structured per-request access line for the dev supervisor's
                                     pretty HTTP view. DISTINGUISHABLE from [chatter_prefix]: the byte
                                     after "[fennec" is ':' here vs ']' there, so [starts_with line
                                     chatter_prefix] is FALSE for an http line — the supervisor must
                                     test [parse_http_line] BEFORE the chatter fallthrough or the line
                                     would be misread as an app log (never silently dropped). *)

(** [starts_with s pfx] is [true] iff [s] begins with [pfx].
    {@ocaml[
      assert (starts_with "fennec:urls web=..." "fennec:urls");
      assert (not (starts_with "fen" "fennec"))
    ]} *)
let starts_with s pfx =
  let lp = String.length pfx in
  String.length s >= lp && String.sub s 0 lp = pfx

(* the dev-URL report, as named endpoints: "[fennec:urls] web=http://localhost:8021 admin=http://…".
   Each token is "<name>=<url>"; names carry no '=' or space (Host_router enforces it) and the URL
   no space, so a single split on ' ' then the FIRST '=' round-trips exactly. *)
(* [name=url name=url …] — the payload shared by the [urls_line] stderr report and the
   [env_test_endpoints] suite variable. One encoder so the two can never drift. *)
let encode_endpoints (named : (string * string) list) : string = String.concat " " (List.map (fun (n, u) -> n ^ "=" ^ u) named)
let urls_line (named : (string * string) list) : string = urls_prefix ^ " " ^ encode_endpoints named

let parse_urls_line (line : string) : (string * string) list option =
  if not (starts_with line urls_prefix) then None
  else
    let lp = String.length urls_prefix in
    String.sub line lp (String.length line - lp)
    |> String.split_on_char ' '
    |> List.filter (fun s -> s <> "")
    |> List.filter_map (fun tok -> match String.index_opt tok '=' with Some i -> Some (String.sub tok 0 i, String.sub tok (i + 1) (String.length tok - i - 1)) | None -> None)
    |> fun pairs -> Some pairs

(* the port-conflict report: "fennec: port 8200 is already in use — …" *)
let port_busy_line (port : int) : string = Printf.sprintf "%s%d is already in use — another server is holding it." port_busy_prefix port

let parse_port_busy (line : string) : int option =
  if not (starts_with line port_busy_prefix) then None
  else
    let s = String.sub line (String.length port_busy_prefix) (String.length line - String.length port_busy_prefix) in
    let n = String.length s and i = ref 0 in
    while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do
      incr i
    done;
    if !i > 0 then int_of_string_opt (String.sub s 0 !i) else None

(* ── structured HTTP access line (server → CLI, for the pretty dev HTTP view) ───────────────────
   Under FENNEC_DEV_UI the server frames each finished request as "[fennec:http] {compact-json}" and
   the supervisor parses it back into an {!Access.t} to render. The payload is {!Access.to_compact_json}
   — one flat object — so the shape lives in ONE place (Access) and this is just the framing. Like the
   urls line, it round-trips, guarded by a test below. *)
let http_line (a : Access.t) : string = http_prefix ^ " " ^ Access.to_compact_json a

let parse_http_line (line : string) : Access.t option =
  if not (starts_with line http_prefix) then None
  else
    (* drop the prefix + the single space, then hand the JSON to Access's parser *)
    let lp = String.length http_prefix in
    let rest = String.sub line lp (String.length line - lp) in
    let rest = if String.length rest > 0 && rest.[0] = ' ' then String.sub rest 1 (String.length rest - 1) else rest in
    Access.of_compact_json rest

(* ──── env constants ──── *)
let%test "env_mode name"        = env_mode = "FENNEC_ENV"
let%test "env_livereload name"  = env_livereload = "FENNEC_LIVERELOAD"
let%test "env_port name"        = env_port = "FENNEC_PORT"
let%test "env_host name"        = env_host = "FENNEC_HOST"
let%test "env_http_port name"   = env_http_port = "FENNEC_HTTP_PORT"
let%test "env_parallelism name" = env_parallelism = "FENNEC_PARALLELISM"
let%test "env_test_url name"    = env_test_url = "HUNT_URL"
let%test "env_test_endpoints name" = env_test_endpoints = "HUNT_ENDPOINTS"
let%test "encode_endpoints round-trips via parse_urls_line" = parse_urls_line (urls_line [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ]) = Some [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ]
let%test "env_test_bin name"        = env_test_bin = "FENNEC_BIN"
let%test "env_test_app_dir name"    = env_test_app_dir = "FENNEC_APP_DIR"
let%test "env_test_server_bc name"  = env_test_server_bc = "FENNEC_SERVER_BC"
let%test "env_test_root name"       = env_test_root = "FENNEC_ROOT"

(* ──── port_in_use_exit ──── *)
let%test "port_in_use_exit value" = port_in_use_exit = 98

(* ──── starts_with ──── *)
let%test "starts_with: matching prefix"  = starts_with "[fennec:urls] foo" "[fennec:urls]"
let%test "starts_with: no match"         = not (starts_with "hello" "[fennec")
let%test "starts_with: exact match"      = starts_with "abc" "abc"
let%test "starts_with: empty prefix"     = starts_with "anything" ""
let%test "starts_with: empty string"     = not (starts_with "" "x")

(* ──── urls_line / parse_urls_line ──── *)
let%test "urls_line carries the prefix"  = starts_with (urls_line [("web", "x")]) urls_prefix

let%test "urls round-trips" =
  parse_urls_line (urls_line [("web", "http://localhost:8200"); ("admin", "http://localhost:8201")])
  = Some [("web", "http://localhost:8200"); ("admin", "http://localhost:8201")]

let%test "urls round-trips (single)" =
  parse_urls_line (urls_line [("web", "http://localhost:8200")])
  = Some [("web", "http://localhost:8200")]

let%test "urls round-trips (empty)" =
  parse_urls_line (urls_line []) = Some []

let%test "urls: '=' in value splits on FIRST '='" =
  parse_urls_line (urls_line [("web", "http://x/?a=1")])
  = Some [("web", "http://x/?a=1")]

let%test "parse_urls rejects a port line"  = parse_urls_line (port_busy_line 8200) = None
let%test "parse_urls rejects chatter"      = parse_urls_line "[fennec] serving 2 endpoint(s)" = None
let%test "parse_urls rejects an app log"   = parse_urls_line "hello from the app" = None

(* ──── port_busy_line / parse_port_busy ──── *)
let%test "port round-trips (8200)"  = parse_port_busy (port_busy_line 8200) = Some 8200
let%test "port round-trips (1)"     = parse_port_busy (port_busy_line 1) = Some 1
let%test "port round-trips (65535)" = parse_port_busy (port_busy_line 65535) = Some 65535

let%test "parse_port rejects a urls line"  = parse_port_busy (urls_line [("web", "http://x")]) = None
let%test "parse_port rejects an app log"   = parse_port_busy "listening on something" = None

(* ──── chatter_prefix ──── *)
let%test "urls line is NOT chatter"   = not (starts_with (urls_line [("web", "x")]) chatter_prefix)
let%test "chatter IS chatter"         = starts_with "[fennec] serving" chatter_prefix

(* ──── http_line / parse_http_line ──── *)
let http_sample_ : Access.t =
  { Access.ts = 1_700_000_000.0; meth = "GET"; path = "/users/42"; status = 200; dur_us = 1402;
    bytes = 2150; ip = Some "203.0.113.7"; req_id = Some "ab12-7"; error = None; version = "HTTP/1.1"; host = "example.com" }

let%test "http_line carries the http prefix" = starts_with (http_line http_sample_) http_prefix

let%test "http line round-trips" = parse_http_line (http_line http_sample_) = Some http_sample_

let%test "http line round-trips an error event" =
  let a = { http_sample_ with Access.status = 500; ip = None; req_id = None; error = Some {|boom "quoted"|} } in
  parse_http_line (http_line a) = Some a

(* the http line must NOT be mistaken for chatter (it shares the "[fennec" stem but diverges at ':') *)
let%test "http line is NOT chatter"        = not (starts_with (http_line http_sample_) chatter_prefix)
let%test "parse_http rejects a chatter line" = parse_http_line "[fennec] serving 2 endpoint(s)" = None
let%test "parse_http rejects a urls line"    = parse_http_line (urls_line [("web", "http://x")]) = None
let%test "parse_urls rejects an http line"   = parse_urls_line (http_line http_sample_) = None
let%test "parse_http rejects an app log"     = parse_http_line "hello from the app" = None
