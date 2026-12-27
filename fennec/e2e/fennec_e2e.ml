module D = Fennec_host.Dev_proto
module J = Yojson.Safe

let member name : J.t -> J.t = function `Assoc l -> Option.value (List.assoc_opt name l) ~default:`Null | _ -> `Null
let text j = match j with `String s -> s | j -> J.to_string j
let refused m = let e = member "error" m in text (match member "reason" e with `Null -> member "error" e | reason -> reason)

let env name = match Sys.getenv_opt name with Some "" -> None | said -> said

(* Booting an app for one phrase takes seconds, so a scenario boots one console and its phrases attach to that. *)
let kept : (string, string * string) Hashtbl.t = Hashtbl.create 4

module type HUNT = sig
  module Websocket : sig
    type t

    val send : ?binary:bool -> t -> string -> unit
    val receive : ?within:float -> t -> string
  end

  module Http : sig
    val websocket :
      ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?protocols:string list -> string -> (Websocket.t -> 'a) -> 'a
  end

  module Browser : sig
    type page

    val wait_for : ?descr:string -> string -> page -> page
  end

  module System : sig
    type sandbox
    type proc
    type input

    val dir : sandbox -> string

    val spawn :
      sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?input:input -> ?stderr:string -> string list -> proc

    val output : proc -> string
    val wait_output : proc -> ?timeout:float -> string -> unit

    val succeed :
      sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?stderr:string -> ?timeout:float -> string list -> string
  end
end

module Make (H : HUNT) = struct
  module S = H.System

  let fennec () = Option.value (env D.env_test_bin) ~default:"fennec"
  let app_dir () = Option.value (env D.env_test_app_dir) ~default:(Sys.getcwd ())
  let root () = Option.value (env D.env_test_root) ~default:(Filename.dirname (Filename.dirname (app_dir ())))
  let server_bc () = env D.env_test_server_bc

  (* set by the client runtime once handlers, signals and the socket are up *)
  let hydrated page = H.Browser.wait_for ~descr:"hydration" "window.__fur_hydrated === true" page

  (* send, and take what comes until [f] has an answer *)
  let connected ask f =
    H.Http.websocket "/websocket" (fun ws ->
        let send fields = H.Websocket.send ws (J.to_string (`Assoc fields)) in
        let rec until f = let m = J.from_string (H.Websocket.receive ws) in
          match text (member "msg" m) with
          | "ping" -> send [ ("msg", `String "pong") ]; until f
          | msg -> ( match f msg m with Some x -> x | None -> until f)
        in
        send [ ("msg", `String "connect"); ("version", `String "1"); ("support", `List [ `String "1" ]) ];
        until (fun msg _ -> if msg = "connected" then Some () else None);
        send (("id", `String "1") :: ask);
        until f)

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

  let told () =
    let lines = try In_channel.with_open_bin (Filename.concat (root ()) ".fennec/agent/events.jsonl") In_channel.input_lines with Sys_error _ -> [] in
    List.filter_map (fun line -> try Some (Yojson.Safe.from_string line) with Yojson.Json_error _ -> None) lines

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
end
