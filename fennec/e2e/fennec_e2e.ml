module D = Paw.Dev_proto
module S = Hunt.System

(* set by the client runtime once handlers, signals and the socket are up *)
let hydrated page = Hunt.Browser.wait_for ~descr:"hydration" "window.__fur_hydrated === true" page

let env = Hunt.Unit.Env.get
let fennec () = Option.value (env D.env_test_bin) ~default:"fennec"
let app_dir () = Option.value (env D.env_test_app_dir) ~default:(Sys.getcwd ())
let root () = Option.value (env D.env_test_root) ~default:(Filename.dirname (Filename.dirname (app_dir ())))
let server_bc () = env D.env_test_server_bc

(* An embedded database in the scenario's folder. The address names no host, so there is no mongosh endpoint to
   fight over a port, and the console finds the server's own socket, never a developer's. *)
let database sb = [ ("MONGO_URL", "burrow://" ^ Filename.concat (S.dir sb) "e2e-db") ]

let dev ?(args = []) sb = S.spawn sb ~env:(database sb) ~cwd:(app_dir ()) (fennec () :: "dev" :: args)
(* not the port: the gateway holds it before the first build is done. A warm start is "ready", a built one "ready in 412ms". *)
let ready ?(timeout = 180.) p = S.wait_output p ~timeout "· watching "

let console sb phrase = S.succeed sb ~env:(database sb) ~cwd:(app_dir ()) [ fennec (); "console"; "--eval"; phrase ]

(* `fennec test` and hunt agree on where a test finds its server. Paw keeps its own copy of the names, since a
   server does not link hunt. *)
let%test "the environment contract" = D.env_test_url = Hunt.App.env_url && D.env_test_endpoints = Hunt.App.env_endpoints

let%test "the endpoint map" =
  let named = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ] in
  D.encode_endpoints named = Hunt.App.encode_endpoints named
