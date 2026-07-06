(* The `fennec test` ⟷ suite environment contract. The CLI SETS these per suite; a suite
   (via {!Http.hunt} / {!Run}) READS them. One source of truth — no stringly-typed drift,
   the same discipline as the dev wire (Paw.Dev_proto), but kept here so the testing
   package stays free of any framework dependency. *)

(* the suite's target instance URL — set per-suite by the harness so each suite hits its own
   isolated server *)
let env_url = "FENNEC_TEST_URL"

(* the instance's port — the server reads it (same var the dev/prod server honours) *)
let env_port = "FENNEC_PORT"

let target_url () = match Sys.getenv_opt env_url with Some u when u <> "" -> Some u | _ -> None

let url_for ~port = Printf.sprintf "http://localhost:%d" port

(* pure target resolution — explicit wins, else the harness env, else a clear error. Pure so
   it is unit-testable without touching the environment. *)
let resolve ~explicit ~from_env =
  match (explicit, from_env) with
  | Some u, _ | None, Some u -> Ok u
  | None, None -> Error "no target URL: pass ~url (or ~base_url), or run via `fennec test` (it sets FENNEC_TEST_URL per suite)"

let resolve_url ~explicit = resolve ~explicit ~from_env:(target_url ())

(* ── Endpoint addressing: the app's forced per-endpoint ports as a `name=url …` map, set per-suite
   by the harness (MIRROR of Paw.Dev_proto.env_test_endpoints, an independent package — equality
   guarded by a test in hunt/test) so a Live/Http suite can address an endpoint BY NAME
   ([goto ~endpoint:"desk"]) instead of splicing a virtual host. ── *)
let env_endpoints = "FENNEC_TEST_ENDPOINTS"

(* pure decode of the `name=url name=url` payload — the inverse of Dev_proto.encode_endpoints,
   re-implemented here (no framework dep). Pure → unit-testable without touching the environment. *)
let parse_endpoints (s : string) : (string * string) list =
  String.split_on_char ' ' s
  |> List.filter (fun t -> t <> "")
  |> List.filter_map (fun tok ->
         match String.index_opt tok '=' with
         | Some i -> Some (String.sub tok 0 i, String.sub tok (i + 1) (String.length tok - i - 1))
         | None -> None)

(* the endpoint map for this suite, [] when not running under `fennec test` (or the app reports none). *)
let endpoints () = match Sys.getenv_opt env_endpoints with Some s when s <> "" -> parse_endpoints s | _ -> []

(* resolve one endpoint [name] against a KNOWN map — [Ok url], or a human error that names the known
   endpoints. The ONE place the lookup + diagnostic wording live: each DSL passes the map it already
   holds (Live [page.endpoints], Http the request context) and surfaces the [Error] its own way (a Live
   step Diag, an Http failwith), so the policy never drifts across the two. Pure → unit-tested here
   without touching the environment. *)
let resolve_endpoint (eps : (string * string) list) (name : string) : (string, string) result =
  match List.assoc_opt name eps with
  | Some url -> Ok url
  | None ->
    let known = match eps with [] -> "none reported — run via `fennec test`" | _ -> String.concat ", " (List.map fst eps) in
    Error (Printf.sprintf "unknown endpoint %S (known: %s)" name known)

(* ── System cut: the harness contract `fennec test system` sets, a System suite reads. MIRROR of
   Paw.Dev_proto.env_test_* (the CLI side); equality guarded by a test in hunt/test.
   Typed accessors so a suite never hand-rolls getenv for these — see Fennec_hunt.System. *)
let env_bin = "FENNEC_BIN"
let env_app_dir = "FENNEC_APP_DIR"
let env_server_bc = "FENNEC_SERVER_BC"
let env_root = "FENNEC_ROOT"

let getenv_opt k = match Sys.getenv_opt k with Some v when v <> "" -> Some v | _ -> None

(* the fennec binary under test; defaults to "fennec" (on PATH) when run outside `fennec test`. *)
let bin () = Option.value (getenv_opt env_bin) ~default:"fennec"
(* the project dir to run `fennec dev` in; defaults to the cwd. *)
let app_dir () = Option.value (getenv_opt env_app_dir) ~default:(Sys.getcwd ())
(* the built server bytecode, if the harness provided it. *)
let server_bc () = getenv_opt env_server_bc
(* the workspace root; defaults two levels up from the app dir (the example layout). *)
let root () = Option.value (getenv_opt env_root) ~default:(Filename.dirname (Filename.dirname (app_dir ())))

(* ──── env constants ──── *)
let%test "env_url name"  = env_url = "FENNEC_TEST_URL"
let%test "env_port name" = env_port = "FENNEC_PORT"
let%test "env_endpoints name" = env_endpoints = "FENNEC_TEST_ENDPOINTS"

(* ──── parse_endpoints (inverse of Dev_proto.encode_endpoints) ──── *)
let%test "parse_endpoints: name=url pairs" = parse_endpoints "web=http://localhost:8201 desk=http://localhost:8202" = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ]
let%test "parse_endpoints: empty → []" = parse_endpoints "" = []
let%test "parse_endpoints: tolerates extra spaces" = parse_endpoints "  web=http://x   desk=http://y  " = [ ("web", "http://x"); ("desk", "http://y") ]
let%test "parse_endpoints: url with a port colon survives (split on FIRST '=')" = parse_endpoints "web=http://localhost:8201" = [ ("web", "http://localhost:8201") ]
let%test "resolve_endpoint: a known name → Ok url" = resolve_endpoint (parse_endpoints "desk=http://localhost:8202") "desk" = Ok "http://localhost:8202"
let%test "resolve_endpoint: an unknown name → Error naming the known ones" =
  match resolve_endpoint (parse_endpoints "press=http://x desk=http://y") "nope" with
  | Error m -> Fennec_hunt_util.contains m "nope" && Fennec_hunt_util.contains m "press" && Fennec_hunt_util.contains m "desk"
  | Ok _ -> false
let%test "resolve_endpoint: no map → Error points at `fennec test`" =
  match resolve_endpoint [] "desk" with Error m -> Fennec_hunt_util.contains m "fennec test" | Ok _ -> false
let%test "env_bin name"        = env_bin = "FENNEC_BIN"
let%test "env_app_dir name"    = env_app_dir = "FENNEC_APP_DIR"
let%test "env_server_bc name"  = env_server_bc = "FENNEC_SERVER_BC"
let%test "env_root name"       = env_root = "FENNEC_ROOT"

(* ──── url_for ──── *)
let%test "url_for: default port" = url_for ~port:8200 = "http://localhost:8200"
let%test "url_for: port 80"      = url_for ~port:80 = "http://localhost:80"
