(* What the `fennec` command and the server that it has started say to each other: variables that one sets, lines that the other one
   prints, and a status. Both sides take the words from here, so neither can change one alone. *)

(* what the command sets for the server *)
let env_mode = "FENNEC_ENV" (* "development" | "production" *)

(* env constants *)
let%test "env_mode name"        = env_mode = "FENNEC_ENV"

let env_livereload = "FENNEC_LIVERELOAD" (* path of the dev control unix socket the CLI pings *)

let%test "env_livereload name"  = env_livereload = "FENNEC_LIVERELOAD"

let env_hold_reload = "FENNEC_DEV_HOLD_RELOAD" (* the livereload greeting waits for [release_frame] *)
let release_frame = "release"
let env_dev_state = "FENNEC_DEV_STATE" (* the name of what the server shows: a page that shows something else is loaded again *)
let patch_frame = "patch " (* the same, with a file: what a page has to do that shows the state before this server's *)
let env_dev_parent = "FENNEC_DEV_PARENT" (* the supervisor's pid; the server self-exits if it changes *)
let env_dev_ui = "FENNEC_DEV_UI" (* "1" → the server reports its URLs for the CLI's banner *)
let env_dev_livereload = "FENNEC_DEV_LIVERELOAD" (* "0" → serve the dev root but suppress livereload (e2e) *)
let env_web_root = "FENNEC_WEB_ROOT" (* the folder of what is served as a file: a server that was not started as a program cannot tell from where it lies *)

let%test "env_web_root name" = env_web_root = "FENNEC_WEB_ROOT"

let env_esbuild_worker = "FENNEC_ESBUILD_WORKER" (* path of the warm esbuild worker socket *)
let env_console = "FENNEC_CONSOLE" (* "1" → serve boots the runtime + the eval engine, NO HTTP (a pure console) *)
let env_console_sock = "FENNEC_CONSOLE_SOCK" (* path of the console eval unix socket the engine listens on (dev only) *)
let env_console_interfaces = "FENNEC_CONSOLE_INTERFACES" (* the folders whose interfaces the console types a phrase against, parted by colons *)
let env_port = "FENNEC_PORT" (* the base port: dev allocates the block from here; prod listens on it *)

let%test "env_port name"        = env_port = "FENNEC_PORT"

let env_host = "FENNEC_HOST" (* the address it listens at: by itself this machine's own one in dev, every one in prod *)

let%test "env_host name"        = env_host = "FENNEC_HOST"

let env_http_port = "FENNEC_HTTP_PORT" (* with TLS: the port where plain HTTP is answered with the way to https *)

let%test "env_http_port name"   = env_http_port = "FENNEC_HTTP_PORT"

let env_parallelism = "FENNEC_PARALLELISM" (* optional worker-domain (per-core) override; auto by default *)

let%test "env_parallelism name" = env_parallelism = "FENNEC_PARALLELISM"

let env_listen_fds = "FENNEC_LISTEN_FDS" (* "port=fd,…": listening sockets the dev supervisor holds across restarts *)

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

(* the per-suite target URL `fennec test` sets so each suite hits its own isolated instance.
   hunt's own name for it (Hunt.App.env_url), repeated because a server does not link hunt; fennec/e2e/test shows
   that the two agree. *)
let env_test_url = "HUNT_URL"

let%test "env_test_url name"    = env_test_url = "HUNT_URL"

(* the app's forced per-endpoint ports as a `name=url …` map, so a suite can address an endpoint
   BY NAME ([goto ~endpoint:"desk"]) without hand-splicing a virtual host. The CLI captures the
   server's own [urls_line] report and re-encodes it here (no prefix), as
   Hunt.App.env_endpoints expects; fennec/e2e/test shows that the two agree. *)
let env_test_endpoints = "HUNT_ENDPOINTS"

let%test "env_test_endpoints name" = env_test_endpoints = "HUNT_ENDPOINTS"

(* the System-cut harness contract: `fennec test system` SETS these, a System suite READS them
   (via Fennec_e2e) so a suite never hand-rolls getenv for the fennec binary, the app dir to run
   `fennec dev` in, the built server (leftover-reclaim), or the workspace root. *)
let env_test_bin = "FENNEC_BIN"             (* the fennec under test (the orchestrating binary) *)

let%test "env_test_bin name"        = env_test_bin = "FENNEC_BIN"

let env_test_app_dir = "FENNEC_APP_DIR"     (* the project to run `fennec dev` in *)

let%test "env_test_app_dir name"    = env_test_app_dir = "FENNEC_APP_DIR"

let env_test_server_bc = "FENNEC_SERVER_BC" (* the built server bytecode *)

let%test "env_test_server_bc name"  = env_test_server_bc = "FENNEC_SERVER_BC"

let env_quick_hash = "FENNEC_QUICK_HASH"
let env_test_root = "FENNEC_ROOT"           (* the dune workspace root *)

let%test "env_test_root name"       = env_test_root = "FENNEC_ROOT"

(* exit code (server → CLI, out of band) *)

(* the server exits with THIS distinct code when it can't bind its port, so the supervisor can tell
   a port conflict (self-heal: reclaim a leftover / name a foreign holder) from a generic crash
   (rate-limited restart). A bare process status carries no other channel for "why", hence a code. *)
let port_in_use_exit = 98

(* port_in_use_exit *)
let%test "port_in_use_exit value" = port_in_use_exit = 98

(* stderr line protocol (server → CLI) *)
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

(* starts_with *)
let%test "starts_with: matching prefix"  = starts_with "[fennec:urls] foo" "[fennec:urls]"

let%test "starts_with: no match"         = not (starts_with "hello" "[fennec")
let%test "starts_with: exact match"      = starts_with "abc" "abc"
let%test "starts_with: empty prefix"     = starts_with "anything" ""
let%test "starts_with: empty string"     = not (starts_with "" "x")
let%test "chatter IS chatter"         = starts_with "[fennec] serving" chatter_prefix

(* the dev-URL report, as named endpoints: "[fennec:urls] web=http://localhost:8021 admin=http://…".
   Each token is "<name>=<url>"; names carry no '=' or space (Host_router enforces it) and the URL
   no space, so a single split on ' ' then the FIRST '=' round-trips exactly. *)
(* [name=url name=url …] — the payload shared by the [urls_line] stderr report and the
   [env_test_endpoints] suite variable. One encoder so the two can never drift. *)
let encode_endpoints (named : (string * string) list) : string = String.concat " " (List.map (fun (n, u) -> n ^ "=" ^ u) named)
let urls_line (named : (string * string) list) : string = urls_prefix ^ " " ^ encode_endpoints named

(* urls_line / parse_urls_line *)
let%test "urls_line carries the prefix"  = starts_with (urls_line [("web", "x")]) urls_prefix

(* chatter_prefix *)
let%test "urls line is NOT chatter"   = not (starts_with (urls_line [("web", "x")]) chatter_prefix)

let parse_urls_line (line : string) : (string * string) list option =
  if not (starts_with line urls_prefix) then None
  else
    let lp = String.length urls_prefix in
    String.sub line lp (String.length line - lp)
    |> String.split_on_char ' '
    |> List.filter (fun s -> s <> "")
    |> List.filter_map (fun tok -> match String.index_opt tok '=' with Some i -> Some (String.sub tok 0 i, String.sub tok (i + 1) (String.length tok - i - 1)) | None -> None)
    |> fun pairs -> Some pairs

let%test "encode_endpoints round-trips via parse_urls_line" = parse_urls_line (urls_line [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ]) = Some [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ]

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

let%test "parse_urls rejects chatter"      = parse_urls_line "[fennec] serving 2 endpoint(s)" = None
let%test "parse_urls rejects an app log"   = parse_urls_line "hello from the app" = None

(* the port-conflict report: "fennec: port 8200 is already in use — …" *)
let port_busy_line (port : int) : string = Printf.sprintf "%s%d is already in use — another server is holding it." port_busy_prefix port

let%test "parse_urls rejects a port line"  = parse_urls_line (port_busy_line 8200) = None

let parse_port_busy (line : string) : int option =
  if not (starts_with line port_busy_prefix) then None
  else
    let s = String.sub line (String.length port_busy_prefix) (String.length line - String.length port_busy_prefix) in
    let n = String.length s and i = ref 0 in
    while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do
      incr i
    done;
    if !i > 0 then int_of_string_opt (String.sub s 0 !i) else None

(* port_busy_line / parse_port_busy *)
let%test "port round-trips (8200)"  = parse_port_busy (port_busy_line 8200) = Some 8200

let%test "port round-trips (1)"     = parse_port_busy (port_busy_line 1) = Some 1
let%test "port round-trips (65535)" = parse_port_busy (port_busy_line 65535) = Some 65535
let%test "parse_port rejects a urls line"  = parse_port_busy (urls_line [("web", "http://x")]) = None
let%test "parse_port rejects an app log"   = parse_port_busy "listening on something" = None

(* A request that was answered. {!Paw.Logger} writes these lines when the command wants to show the requests itself. *)
let http_line a = http_prefix ^ " " ^ Paw.Access.to_compact_json a

(* http_line / parse_http_line *)
let%fixture http_sample_ () =
  { (Paw.Access.make ~meth:"GET" ~path:"/users/42" ~status:200 ~dur_us:1402 ~bytes:2150 ~ip:(Some "203.0.113.7") ~req_id:(Some "ab12-7") ~version:"HTTP/1.1"
       ~host:"example.com" ()) with
    ts = 1_700_000_000.0 }

let%test "http_line carries the http prefix" = starts_with (http_line (http_sample_ ())) http_prefix

(* the http line must NOT be mistaken for chatter (it shares the "[fennec" stem but diverges at ':') *)
let%test "http line is NOT chatter"        = not (starts_with (http_line (http_sample_ ())) chatter_prefix)

let%test "parse_urls rejects an http line"   = parse_urls_line (http_line (http_sample_ ())) = None

let parse_http_line line =
  let before = http_prefix ^ " " in
  if starts_with line before then Access_line.read (String.sub line (String.length before) (String.length line - String.length before)) else None

let%test "parse_http rejects a chatter line" = parse_http_line "[fennec] serving 2 endpoint(s)" = None
let%test "parse_http rejects a urls line"    = parse_http_line (urls_line [("web", "http://x")]) = None
let%test "parse_http rejects an app log"     = parse_http_line "hello from the app" = None

let%test "http line round-trips" = parse_http_line (http_line (http_sample_ ())) = Some (http_sample_ ())

let%test "http line round-trips an error event" =
  let a = { (http_sample_ ()) with status = 500; ip = None; req_id = None; error = Some {|boom "quoted"|} } in
  parse_http_line (http_line a) = Some a
