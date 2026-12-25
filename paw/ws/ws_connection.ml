(* One live websocket on the server's side. The fiber that serves it reads. Beside it one fiber writes what waits in the outbox,
   and one looks whether the other side is still there. Whichever way the reading ends, the other two end with it, so that a
   closed websocket leaves nothing behind.

   Sending never waits. Whoever tells many of a change, which is the fiber that has made it, must not be held up by one of them
   that reads slowly or not at all: a laptop that sleeps, a bad network, somebody who means harm. Who falls too far behind is
   closed instead. A browser connects again and asks for what it lacks, and what it has asked for may be as long as it has to be. *)

(* so many bytes may wait beyond what the client has asked for itself *)
let most_behind = 16 * 1024 * 1024

(* the next message is read once less than this waits, so that nobody asks for more and more and takes nothing of it *)
let room = 1024 * 1024

(* what waits goes out in pieces of about this size, and not each frame by itself *)
let piece = 64 * 1024

(* less than this goes as it is: it has room in one packet, and the smallest would only grow *)
let worthwhile = 1024

(* so many looks without a sign of life, and the other side is gone *)
let patience = 4

(* how long the last frames may take, in seconds *)
let farewell = 10.

let frame ?(payload = "") opcode = { Ws.fin = true; rsv1 = false; opcode; payload }

(* what a frame that waits takes in memory, for an empty one is not nothing: a client can ask for millions of them with its pings *)
let weight (frame : Ws.frame) = 100 + String.length frame.payload

let serve ~sw ~clock ~came ?(ping_every = 30.) ~compressed ~failed (r : Eio.Buf_read.t) (w : Eio.Buf_write.t) (setup : Ws_channel.t -> unit) =
  let outbox : Ws.frame Eio.Stream.t = Eio.Stream.create max_int and over = Atomic.make false in
  let taken = Eio.Condition.create () in
  (* nothing is too much while the client's own message is answered *)
  let waiting = Atomic.make 0 and allowed = Atomic.make max_int in
  let answered () = Atomic.set allowed (Atomic.get waiting + most_behind) in
  let too_slow, tell_too_slow = Eio.Promise.create () in
  let post (frame : Ws.frame) =
    if not (Atomic.get over) then begin
      Eio.Stream.add outbox frame;
      if Atomic.fetch_and_add waiting (weight frame) > Atomic.get allowed then ignore (Eio.Promise.try_resolve tell_too_slow ())
    end
  in
  let until_waiting_at_most size = Eio.Condition.loop_no_mutex taken (fun () -> if Atomic.get waiting <= size || Atomic.get over then Some () else None) in
  let ws =
    { Ws_channel.send = (fun payload -> post (frame Text ~payload)); flush = (fun () -> until_waiting_at_most 0); on_text = ignore; on_close = ignore;
      may_stay = (fun () -> true) }
  in

  (* What goes out in one go is compressed as one text. Nothing waits in here, so nobody else uses the deflater meanwhile. *)
  let put frame =
    let together = compressed = `Together && Atomic.get waiting >= worthwhile in
    let rec put size ~first (frame : Ws.frame) =
      let pack = frame.opcode = Text && (together || (compressed = `Each && String.length frame.payload >= worthwhile)) in
      Ws.write_frame w (if pack then { frame with rsv1 = true; payload = Deflate.compress ~first frame.payload } else frame);
      let size = size + weight frame and first = first && not (pack && together) in
      match if size < piece then Eio.Stream.take_nonblocking outbox else None with Some frame -> put size ~first frame | None -> size
    in
    put 0 ~first:true frame
  in
  let rec write () =
    let frame = Eio.Stream.take outbox in
    if not (Atomic.get over) then begin
      let size = put frame in
      Eio.Buf_write.flush w;
      ignore (Atomic.fetch_and_add waiting (-size));
      Eio.Condition.broadcast taken;
      write ()
    end
  in

  (* It is there if something has come from it, or if its own message is still being answered: nobody reads what it sends then. While
     something is on its way to it, [Peer] sees whether it goes on, and it could not say anything before it has that. *)
  let rec watch ~silent ~before =
    match Eio.Time.with_timeout clock ping_every (fun () -> Ok (Eio.Promise.await too_slow)) with
    | Ok () -> `Close 1013 (* Try Again Later *)
    | Error `Timeout ->
      let now = came () and is_busy = Eio.Buf_write.pending_bytes w > 0 in
      let silent = if now <> before || is_busy || Atomic.get allowed = max_int then 0 else silent + 1 in
      if silent = patience then `Gone
      else
        match ws.may_stay () with
        | true -> if not is_busy then post (frame Ping); watch ~silent ~before:now
        | false -> `Close 1008 (* Policy Violation *)
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception e -> failed e (Printexc.get_raw_backtrace ()); `Close 1011
  in

  let next () =
    if Atomic.get waiting > room then until_waiting_at_most room;
    match Ws.read_frame r with frame -> frame | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception _ -> Ws.Eof
  in
  (* A complete message goes to the app. A compressed one inflates under the message limit (a bomb: 1009, Message Too Big); a
     corrupt one fails the connection (RFC 7692 §8: 1007) and does not reach the app as raw bytes. Nor does a text that is no
     UTF-8 (RFC 6455 §8.1): sent on to others, it would end their connections. *)
  let rec deliver kind ~rsv1 payload =
    match if rsv1 then Deflate.decompress ~limit:Ws.max_message_size payload else payload with
    | exception Deflate.Too_large -> `Close 1009
    | exception Failure _ -> `Close 1007
    | text when kind = Ws.Text && not (String.is_valid_utf_8 text) -> `Close 1007
    | text -> (
      Atomic.set allowed max_int;
      match ws.on_text text with
      | () -> answered (); read None
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> failed e (Printexc.get_raw_backtrace ()); `Close 1011)
  (* [part] is the message whose fragments are coming in; control frames may come between them *)
  and read part =
    match (next (), part) with
    | Ws.Eof, _ -> `Gone
    | Protocol_error _, _ | Frame { opcode = Other _; _ }, _ -> `Close 1002
    | Frame { opcode = Close; _ }, _ -> `Close 1000
    | Frame { opcode = Ping; payload; _ }, _ -> post (frame Pong ~payload); read part
    | Frame { opcode = Pong; _ }, _ -> read part
    | Frame { opcode = (Text | Binary) as kind; fin; rsv1; payload }, None ->
      if fin then deliver kind ~rsv1 payload
      else begin
        let buf = Buffer.create (2 * String.length payload) in
        Buffer.add_string buf payload;
        read (Some (kind, rsv1, buf))
      end
    | Frame { opcode = Continuation; fin; payload; _ }, Some (kind, rsv1, buf) ->
      Buffer.add_string buf payload;
      if Buffer.length buf > Ws.max_message_size then `Close 1009 else if fin then deliver kind ~rsv1 (Buffer.contents buf) else read part
    | Frame { opcode = Text | Binary; _ }, Some _ | Frame { opcode = Continuation; _ }, None -> `Close 1002
  in

  setup ws;
  answered ();
  Eio.Fiber.fork_daemon ~sw (fun () -> (try write () with Eio.Buf_write.Flush_aborted -> ()); `Stop_daemon);
  (* Whatever ends it, what waits is dropped, and the app hears of it once. What it does then is not cancelled halfway:
     subscriptions end there. *)
  let ended () =
    Atomic.set over true;
    while Option.is_some (Eio.Stream.take_nonblocking outbox) do () done;
    Eio.Condition.broadcast taken;
    try Eio.Cancel.protect ws.on_close with e -> failed e (Printexc.get_raw_backtrace ())
  in
  let last = Fun.protect ~finally:ended (fun () -> Eio.Fiber.first (fun () -> read None) (fun () -> watch ~silent:0 ~before:(came ()))) in
  let heard_of_it =
    match last with
    | `Gone -> false
    | `Close code ->
      Ws.write_frame w (Ws.close_frame ~code ());
      Eio.Time.with_timeout clock farewell (fun () -> Ok (Eio.Buf_write.flush w)) = Ok ()
  in
  if not heard_of_it then begin
    (* what the other side does not take would hold the connection for as long as it likes, unless the switch fails *)
    Eio.Switch.fail sw Peer.Gone;
    Eio.Fiber.check ()
  end

(* ──── tests: real pairs of sockets, the server's end served here, the other one in the hands of the test ──── *)

(* [connect ()] is the browser's end of a new connection, and the promise that the server is done with it *)
let%fixture serving_ ?ping_every ?(compressed = `No) ?(failed = ignore) setup test =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun outer ->
  let connect () =
    let server, browser = Eio_unix.Net.socketpair_stream ~sw:outer () in
    let over, tell_over = Eio.Promise.create () in
    Eio.Fiber.fork_daemon ~sw:outer (fun () ->
        (try
           Eio.Switch.run @@ fun sw ->
           let peer = Peer.watched ~sw ~timeout:Eio.Time.Timeout.none server in
           Eio.Buf_write.with_flow (Peer.flow peer) @@ fun w ->
           let r = Eio.Buf_read.of_flow (Peer.flow peer) ~max_size:max_int in
           serve ~sw ~clock ~came:(fun () -> Peer.came peer) ?ping_every ~compressed ~failed:(fun e _ -> failed e) r w setup
         with Peer.Gone -> ());
        Eio.Resource.close server;
        Eio.Promise.resolve tell_over ();
        `Stop_daemon);
    (browser, over)
  in
  Eio.Time.with_timeout_exn clock 10. (fun () -> test ~clock connect)

let%fixture say_ ?(rsv1 = false) ?(opcode = Ws.Text) browser payload =
  let w = Eio.Buf_write.create 1024 in
  Ws.write_masked_frame w { Ws.fin = true; rsv1; opcode; payload };
  Eio.Flow.copy_string (Eio.Buf_write.serialize_to_string w) browser

let%fixture ears_ browser = Eio.Buf_read.of_flow browser ~max_size:max_int

(* the server's next frame: its first byte, and its payload *)
let%fixture hear_ r =
  let first = Eio.Buf_read.uint8 r in
  let size = match Eio.Buf_read.uint8 r with 126 -> Eio.Buf_read.BE.uint16 r | 127 -> Int64.to_int (Eio.Buf_read.BE.uint64 r) | n -> n in
  (first, Eio.Buf_read.take size r)

let%fixture text_ payload = (0x81, payload)
let%fixture ping_ = (0x89, "")
let%fixture closed_ code = (0x88, (Ws.close_frame ~code ()).payload)

let%test_unit "a message goes to the app and its answer back; a websocket that is closed or breaks off is over at once, and the app hears of it once" =
  let ended = ref 0 in
  serving_ (fun ch -> ch.on_text <- (fun text -> ch.send ("echo " ^ text)); ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears_ browser in
      say_ browser "one";
      Hunt_unit.check "the answer" (hear_ r = text_ "echo one");
      say_ browser ~opcode:Close "\003\232";
      Hunt_unit.check "the close is answered" (hear_ r = closed_ 1000);
      Eio.Promise.await over;
      let browser, over = connect () in
      Eio.Resource.close browser;
      Eio.Promise.await over);
  Hunt_unit.check "ends that the app has heard of" (!ended = 2)

let%test_unit "who tells many of something does not wait for one that never reads: the others hear all of it, and that one is closed once it is too far behind [budget 1000ms: 40 MB through sockets]" =
  let channels = ref [] and gone = ref 0 in
  serving_ (fun ch -> channels := ch :: !channels; ch.on_close <- (fun () -> incr gone)) (fun ~clock:_ connect ->
      let _deaf, over = connect () in
      Eio.Fiber.yield ();
      let others = List.init 2 (fun _ -> ears_ (fst (connect ()))) in
      Eio.Fiber.yield ();
      let text = String.make 4096 'x' in
      let tell n = for _ = 1 to n do List.iter (fun (ch : Ws_channel.t) -> ch.send text) !channels; Eio.Fiber.yield () done in
      let hear n = Eio.Fiber.all (List.map (fun r () -> for _ = 1 to n do Hunt_unit.check "heard" (hear_ r = text_ text) done) others) in
      Hunt_unit.check "connected" (List.length !channels = 3);
      Eio.Fiber.both (fun () -> tell 2000) (fun () -> hear 2000);
      Hunt_unit.check "8 MB behind, and still there" (not (Eio.Promise.is_resolved over) && !gone = 0);
      Eio.Fiber.both (fun () -> tell 3000) (fun () -> hear 3000);
      Hunt_unit.check "more than 16 MB, and its subscriptions are over" (!gone = 1))

let%test_unit "a client that vanished without a word is found out; one that answers pings stays [budget 1000ms: waits for the silent looks]" =
  let ended = ref 0 in
  serving_ ~ping_every:0.01 (fun ch -> ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let there, there_over = connect () and _vanished, over = connect () in
      let r = ears_ there in
      let rec answer n = if n > 0 then begin Hunt_unit.check "asked" (hear_ r = ping_); say_ there ~opcode:Pong ""; answer (n - 1) end in
      Eio.Fiber.first (fun () -> Eio.Promise.await over) (fun () -> answer max_int);
      Hunt_unit.check "only the silent one is gone" (!ended = 1 && not (Eio.Promise.is_resolved there_over));
      Eio.Promise.await there_over)

let%test_unit "whoever may not stay is closed, and one of whom that cannot be said, too [budget 1000ms: waits for a few looks]" =
  let ended = ref 0 and failures = ref 0 and looks = ref 0 in
  let may_stay = ref (fun () -> incr looks; true) in
  let setup (ch : Ws_channel.t) = ch.may_stay <- (fun () -> !may_stay ()); ch.on_close <- (fun () -> incr ended) in
  serving_ ~ping_every:0.01 ~failed:(fun _ -> incr failures) setup (fun ~clock:_ connect ->
      let ends_with code =
        let browser, over = connect () in
        let r = ears_ browser in
        let rec frame () = match hear_ r with first, _ when first = fst ping_ -> say_ browser ~opcode:Pong ""; frame () | other -> other in
        Hunt_unit.check_eq "how it is closed" ~expected:(closed_ code) ~got:(frame ());
        Eio.Promise.await over
      in
      may_stay := (fun () -> incr looks; !looks < 3);
      ends_with 1008;
      may_stay := (fun () -> failwith "the database is away");
      ends_with 1011);
  Hunt_unit.check "asked again and again, and closed once" (!looks = 3 && !ended = 2 && !failures = 1)

let%test_unit "what a client has asked for is as long as it has to be, and takes the time it takes [budget 1000ms: 40 MB through a socket, waits]" =
  let clock_ = ref None in
  let answer (ch : Ws_channel.t) = function
    | "much" -> for _ = 1 to 5 do ch.send (String.make (8 * 1024 * 1024) 'x') done
    | _ -> Eio.Time.sleep (Option.get !clock_) 0.1; ch.send "late"
  in
  serving_ ~ping_every:0.01 (fun ch -> ch.on_text <- answer ch) (fun ~clock connect ->
      clock_ := Some clock;
      let browser, over = connect () in
      let r = ears_ browser in
      let rec text () = match hear_ r with first, payload when first = 0x81 -> payload | _ -> text () in
      say_ browser "much";
      for _ = 1 to 5 do Eio.Time.sleep clock 0.015; Hunt_unit.check "a piece" (String.length (text ()) = 8 * 1024 * 1024) done;
      say_ browser "slow";
      Hunt_unit.check "an answer that takes longer than silence may last" (text () = "late");
      Hunt_unit.check "still there" (not (Eio.Promise.is_resolved over)))

let%test_unit "a client that pings and does not read is not read either, until it does [budget 1000ms: waits until nothing goes on]" =
  serving_ ignore (fun ~clock connect ->
      let browser, _ = connect () in
      (* 40 MB: Linux has room for some of them on the way, and for as many answers *)
      let pings = 300_000 and sent = ref 0 and payload = String.make 125 'p' in
      let thousand =
        let w = Eio.Buf_write.create 200_000 in
        for _ = 1 to 1000 do Ws.write_masked_frame w (frame ~payload Ping) done;
        Eio.Buf_write.serialize_to_string w
      in
      let rec still before = Eio.Time.sleep clock 0.05; if !sent > before then still !sent in
      Eio.Fiber.both
        (fun () -> while !sent < pings do Eio.Flow.copy_string thousand browser; sent := !sent + 1000 done)
        (fun () ->
          still (-1);
          Hunt_unit.check (Printf.sprintf "it has to stop, and %d were taken" !sent) (!sent < pings);
          let r = ears_ browser in
          for _ = 1 to pings do Hunt_unit.check "each is answered" (hear_ r = (0x8a, payload)) done))

let%test_unit "flush waits until the client has taken all, or is gone" =
  let steps = ref [] in
  let step s = steps := s :: !steps in
  serving_ (fun ch -> ch.on_text <- (fun _ -> ch.send (String.make 4_000_000 'x'); step "sent"; ch.flush (); step "taken")) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears_ browser in
      say_ browser "one";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it waits" (!steps = [ "sent" ]);
      ignore (hear_ r);
      say_ browser "two";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it has gone on" (!steps = [ "sent"; "taken"; "sent" ]))

let%test_unit "what the app's callback raises is told, and closes the websocket with 1011" =
  let told = ref [] in
  serving_ ~failed:(fun e -> told := e :: !told) (fun ch -> ch.on_text <- (fun _ -> failwith "no such room")) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say_ browser "one";
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1011);
      Eio.Promise.await over);
  Hunt_unit.check "told" (!told = [ Failure "no such room" ])

let%test_unit "a text that is no UTF-8 closes the connection (1007) and never reaches the app; binary data does" =
  let got = ref [] in
  serving_ (fun ch -> ch.on_text <- (fun text -> got := text :: !got)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say_ browser "Gr\xc3\xbc\xc3\x9fe";
      say_ browser ~opcode:Binary "\xff\x00";
      say_ browser "a letter cut in half: \xc3";
      say_ browser "after";
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "what the app got" (!got = [ "\xff\x00"; "Grüße" ])

let%test_unit "compressed: a corrupt message closes the connection (1007) and never reaches the app" =
  let got = ref [] in
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun text -> got := text :: !got; ch.send text)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears_ browser in
      say_ browser ~rsv1:true (Deflate.compress "hello");
      Hunt_unit.check "what is small comes as it is" (hear_ r = text_ "hello");
      say_ browser ~rsv1:true "\xff\xff\xff";
      say_ browser ~rsv1:true (Deflate.compress "after");
      Hunt_unit.check "closed" (hear_ r = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "only the good one" (!got = [ "hello" ])

let%test_unit "compressed: what goes out in one go is one text, for each client by itself" =
  let texts = List.init 40 (Printf.sprintf "document %d of a page, which looks like all the others of it") in
  let size = List.fold_left (fun sum text -> sum + String.length text) 0 texts in
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send texts)) (fun ~clock:_ connect ->
      let clients = List.init 2 (fun _ -> let browser, _ = connect () in (browser, ears_ browser, Deflate.browser_ ())) in
      for _ = 1 to 3 do
        List.iter (fun (browser, _, _) -> say_ browser "a page, please") clients;
        List.iter (fun (_, r, inflate) ->
            let frames = List.map (fun _ -> hear_ r) texts in
            Hunt_unit.check "all are compressed" (List.for_all (fun (first, _) -> first = 0xc1) frames);
            Hunt_unit.check "and come out" (List.map (fun (_, payload) -> inflate payload) frames = texts);
            Hunt_unit.check "much smaller" (5 * List.fold_left (fun sum (_, payload) -> sum + String.length payload) 0 frames < size))
          clients
      done)

let%test_unit "compressed: for a client that keeps nothing each message is one by itself" =
  let long = String.concat " " (List.init 400 string_of_int) in
  serving_ ~compressed:`Each (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send [ long; "short"; long ])) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears_ browser in
      say_ browser "go";
      let alone () = match hear_ r with first, payload -> first = 0xc1 && Deflate.decompress payload = long in
      Hunt_unit.check "the first" (alone ());
      Hunt_unit.check "a short one" (hear_ r = text_ "short");
      Hunt_unit.check "the last" (alone ()))

let%test_unit "compressed: an inflate bomb closes with 1009 and is never materialised for the app [budget 400ms: deflates then inflates 16 MB of zeros]" =
  let bomb = Deflate.compress (String.make (Ws.max_message_size + 1) '\000') and got = ref 0 in
  Hunt_unit.check "a small one" (String.length bomb < 128 * 1024);
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> incr got)) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      say_ browser ~rsv1:true bomb;
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1009));
  Hunt_unit.check "messages" (!got = 0)
