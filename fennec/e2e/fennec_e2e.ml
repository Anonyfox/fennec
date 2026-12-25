module D = Fennec_host.Dev_proto
module S = Hunt.System

(* set by the client runtime once handlers, signals and the socket are up *)
let hydrated page = Hunt.Browser.wait_for ~descr:"hydration" "window.__fur_hydrated === true" page

(* ── the socket ── *)

module J = Yojson.Safe

let member name : J.t -> J.t = function `Assoc l -> Option.value (List.assoc_opt name l) ~default:`Null | _ -> `Null
let text j = match j with `String s -> s | j -> J.to_string j

(* send, and take what comes until [f] has an answer *)
let connected ask f =
  Hunt.Http.websocket "/websocket" (fun ws ->
      let send fields = Hunt.Websocket.send ws (J.to_string (`Assoc fields)) in
      let rec until f = let m = J.from_string (Hunt.Websocket.receive ws) in
        match text (member "msg" m) with
        | "ping" -> send [ ("msg", `String "pong") ]; until f
        | msg -> ( match f msg m with Some x -> x | None -> until f)
      in
      send [ ("msg", `String "connect"); ("version", `String "1"); ("support", `List [ `String "1" ]) ];
      until (fun msg _ -> if msg = "connected" then Some () else None);
      send (("id", `String "1") :: ask);
      until f)

let refused m = let e = member "error" m in text (match member "reason" e with `Null -> member "error" e | reason -> reason)

let published ?(params = []) name =
  let docs = ref [] in
  connected [ ("msg", `String "sub"); ("name", `String name); ("params", `List params) ] (fun msg m ->
      match msg with
      | "added" ->
        let fields = match member "fields" m with `Assoc l -> l | _ -> [] in
        docs := ((text (member "collection" m), `Assoc (("_id", member "id" m) :: fields)) : string * J.t) :: !docs;
        None
      | "ready" when member "subs" m = `List [ `String "1" ] -> Some (List.rev !docs)
      | "nosub" -> failwith (Printf.sprintf "the publication %S: %s" name (refused m))
      | _ -> None)

let called ?(params = []) name =
  connected [ ("msg", `String "method"); ("method", `String name); ("params", `List params) ] (fun msg m ->
      if msg <> "result" then None else Some (if member "error" m = `Null then Ok (member "result" m) else Error (refused m)))

let env = Hunt.Unit.Env.get
let fennec () = Option.value (env D.env_test_bin) ~default:"fennec"
let app_dir () = Option.value (env D.env_test_app_dir) ~default:(Sys.getcwd ())
let root () = Option.value (env D.env_test_root) ~default:(Filename.dirname (Filename.dirname (app_dir ())))
let server_bc () = env D.env_test_server_bc

(* An embedded database in the scenario's folder. The address names no host, so there is no mongosh endpoint to
   fight over a port, and it ends with the scenario, so nothing waits for the disk. The console finds the server's own socket, never a developer's. *)
let database sb = [ ("MONGO_URL", "burrow://" ^ Filename.concat (S.dir sb) "e2e-db?nosync"); (D.env_quick_hash, "1") ]

(* A scenario ends its programs without a word, so what they keep in the temporary folder has to go with its own. *)
let temporary sb =
  let dir = Filename.concat (S.dir sb) "tmp" in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  [ ("TMPDIR", dir) ]

let dev ?(args = []) ?(env = []) ?input sb =
  let own = List.filter (fun (name, _) -> not (List.mem_assoc name env)) (database sb @ temporary sb) in
  S.spawn sb ?input ~env:(env @ own) ~cwd:(app_dir ()) (fennec () :: "dev" :: args)

(* not the port: the gateway holds it before the first build is done *)
let ready ?(timeout = 180.) p = S.wait_output p ~timeout "· watching "

(* Booting an app for one phrase takes seconds, so a scenario boots one console and its phrases attach to that. *)
let kept : (string, string * string) Hashtbl.t = Hashtbl.create 4

let console sb phrase =
  let run args = fennec () :: "console" :: args and env = database sb @ temporary sb and cwd = app_dir () in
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
