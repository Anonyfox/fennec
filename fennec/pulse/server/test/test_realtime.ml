(* End-to-end proof of the realtime stack over real websockets, without a browser. In one Eio process: Paw's own server with the DDP
   paw over a reactive instance on the in-memory engine, and clients (Hunt.Websocket) that shake hands, subscribe and call methods.

   It exercises the whole server stack across a socket: HTTP upgrade ↔ RFC 6455 framing ↔ Ws_channel ↔ Session ↔ Reactive ↔
   Minimongo observe → sub-tagged delta → frame. Exits 0 on PASS. *)

module R = Fennec_pulse.Reactive.Mini
module D = Fennec_pulse_server.Make (R)
module Msg = Fennec_ddp.Message
module B = Bson
module Frame = Paw.Parts.Ws

let tasks = R.Collection.create ~name:"tasks" (Minimongo.create ())
let add title = R.Collection.insert tasks (B.doc [ ("title", B.str title) ])

let check what ok = if not ok then begin Printf.printf "realtime e2e: FAIL: %s\n%!" what; exit 1 end

type client = { send : Msg.t -> unit; hear : unit -> Msg.t }

let rec until client wanted = let message = client.hear () in if not (wanted message) then until client wanted

(* shakes hands and subscribes to the tasks *)
let connect ~sw ~net port =
  let ws = Hunt.Websocket.connect ~sw ~net (Printf.sprintf "ws://127.0.0.1:%d/websocket" port) in
  let client = { send = (fun m -> Hunt.Websocket.send ws (Msg.encode m)); hear = (fun () -> Msg.decode (Hunt.Websocket.receive ws)) } in
  client.send (Msg.Connect { session = None; version = "1"; support = [ "1" ] });
  client.send (Msg.Sub { id = "s1"; name = "tasks"; params = []; have = None });
  client

(* subscribes as well, and never reads a byte of what it is told: Hunt's client would read ahead *)
let deaf ~sw ~net port =
  let flow = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Buf_write.with_flow flow @@ fun w ->
  Eio.Buf_write.string w "GET /websocket HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n";
  let say m = Frame.write_frame ~mask:"mask" w { Frame.fin = true; rsv1 = false; opcode = Text; payload = Msg.encode m } in
  say (Msg.Connect { session = None; version = "1"; support = [ "1" ] });
  say (Msg.Sub { id = "s1"; name = "tasks"; params = []; have = None })

let is_ready = function Msg.Ready _ -> true | _ -> false
let is_added = function Msg.Added _ -> true | _ -> false

let round_trip client =
  check "the handshake is answered" (match client.hear () with Msg.Connected _ -> true | _ -> false);
  let added = ref 0 in
  until client (fun m -> if is_added m then incr added; is_ready m);
  check "what is there comes before ready" (!added = 1);
  client.send (Msg.Method { method_ = "addTask"; params = [ B.str "second" ]; id = "m1"; random_seed = None });
  let result = ref false and pushed = ref false in
  until client (fun m -> (match m with Msg.Result { id = "m1"; _ } -> result := true | Msg.Added _ -> pushed := true | _ -> ()); !result && !pushed)

(* 8 KB that do not compress: the system itself takes some megabytes for a socket that nobody reads *)
let long_title () = String.init 8192 (fun _ -> Char.chr (33 + Random.int 90))

(* so long takes a write until each of [clients] has heard of it, in the middle of [n] writes *)
let heard ~clock clients n =
  let once _ =
    let start = Eio.Time.now clock in
    ignore (add (long_title ()));
    List.iter (fun client -> until client is_added) clients;
    Eio.Time.now clock -. start
  in
  List.nth (List.sort compare (List.init n once)) (n / 2) *. 1000.

let () =
  let _ = add "first" in
  R.publish "tasks" (fun _ -> R.Cursor (R.cursor tasks ()));
  R.methods [ ("addTask", fun _ args -> match args with [ B.String title ] -> B.String (add title) | _ -> B.Null) ];
  let port =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port = match Unix.getsockname s with Unix.ADDR_INET (_, port) -> port | _ -> assert false in
    Unix.close s; port
  in
  Unix.putenv "FENNEC_PORT" (string_of_int port);
  Unix.putenv "FENNEC_HOST" "127.0.0.1";
  Unix.putenv "FENNEC_SECRET" (String.make 64 'x');
  let app = Paw.Endpoint.make ~name:"realtime" ~hosts:[ "*" ] () |> Paw.Endpoint.use (D.paw ~origins:[ "*.friends.test" ] ~user_id:(fun _ -> None) ()) in
  let router = match Paw.Host_router.build [ ("realtime", [ "*" ], app) ] with Ok router -> router | Error _ -> assert false in
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let listening, ready = Eio.Promise.create () in
  let serve () = ignore (Paw.Server.run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router) in
  Eio.Fiber.first serve (fun () ->
      Eio.Promise.await listening;
      Eio.Switch.run @@ fun sw ->
      round_trip (connect ~sw ~net port);
      let opens_for origin =
        match Hunt.Websocket.connect ~sw ~net ~headers:[ ("Origin", origin) ] (Printf.sprintf "ws://127.0.0.1:%d/websocket" port) with
        | _ -> true
        | exception _ -> false
      in
      check "a page of a named origin may connect" (opens_for "https://app.friends.test");
      check "any other page may not" (not (opens_for "https://evil.test"));
      let a = connect ~sw ~net port and b = connect ~sw ~net port in
      List.iter (fun client -> until client is_ready) [ a; b ];
      let alone = heard ~clock [ a; b ] 200 in
      (* one that subscribes and never reads: whoever writes does not wait for it, and the others hear of each write as before *)
      deaf ~sw ~net port;
      let beside =
        match Eio.Time.with_timeout clock 30. (fun () -> Ok (heard ~clock [ a; b ] 2500)) with
        | Ok ms -> ms
        | Error `Timeout -> check "the others hear of each write beside a client that never reads" false; nan
      in
      Printf.printf "realtime e2e: PASS; two clients hear of a write after %.2f ms, beside one that never reads after %.2f\n%!" alone beside;
      exit 0)
