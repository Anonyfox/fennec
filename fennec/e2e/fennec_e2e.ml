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
   fight over a port, and it ends with the scenario, so nothing waits for the disk. The console finds the server's own socket, never a developer's. *)
let database sb = [ ("MONGO_URL", "burrow://" ^ Filename.concat (S.dir sb) "e2e-db?nosync") ]

let dev ?(args = []) sb = S.spawn sb ~env:(database sb) ~cwd:(app_dir ()) (fennec () :: "dev" :: args)
(* not the port: the gateway holds it before the first build is done. A warm start is "ready", a built one "ready in 412ms". *)
let ready ?(timeout = 180.) p = S.wait_output p ~timeout "· watching "

(* Booting an app for one phrase takes seconds, so a scenario boots one console and its phrases attach to that. *)
let kept : (string, string * string) Hashtbl.t = Hashtbl.create 4

let console sb phrase =
  let run args = fennec () :: "console" :: args and env = database sb and cwd = app_dir () in
  let socket =
    match Hashtbl.find_opt kept (S.dir sb) with
    | Some socket -> socket
    | None ->
      let p = S.spawn sb ~env ~cwd (run [ "--keep" ]) in
      S.wait_output p ~timeout:180. "console: ready";
      let said line = match String.index_opt line '=' with
        | Some i when String.sub line 0 i = D.env_console_sock -> Some (D.env_console_sock, String.sub line (i + 1) (String.length line - i - 1))
        | _ -> None
      in
      let socket = List.find_map said (String.split_on_char '\n' (S.output p)) |> Option.get in
      Hashtbl.add kept (S.dir sb) socket;
      socket
  in
  S.succeed sb ~env:(socket :: env) ~cwd (run [ "--eval"; phrase ])

(* `fennec test` and hunt agree on where a test finds its server. Paw keeps its own copy of the names, since a
   server does not link hunt. *)
let%test "the environment contract" = D.env_test_url = Hunt.App.env_url && D.env_test_endpoints = Hunt.App.env_endpoints

let%test "the endpoint map" =
  let named = [ ("web", "http://localhost:8201"); ("desk", "http://localhost:8202") ] in
  D.encode_endpoints named = Hunt.App.encode_endpoints named
