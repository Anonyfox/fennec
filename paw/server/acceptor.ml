(* Takes the connections from listening sockets, each in a fiber of its own. *)

(* when none can be accepted: so long until it is tried again, and until that is told once more *)
let pause = 0.1
let told_every = 60.

(* it did not wait until its turn came *)
let has_left = function
  | Eio.Io ((Eio.Net.E (Connection_reset _) | Eio.Exn.X (Eio_unix.Unix_error (Unix.ECONNABORTED, _, _))), _) -> true
  | _ -> false

(* a socket for both families has 203.0.113.7 as ::ffff:203.0.113.7 *)
let plain = function `Tcp (address, port) -> `Tcp (Ip.plain address, port) | `Unix _ as other -> other

let serve ~clock ~places ~stop ~on_error ~told ~on_trouble doors =
  Eio.Switch.run ~name:"connections" @@ fun sw ->
  let connection handle flow addr () =
    Fun.protect ~finally:(fun () -> Eio.Flow.close flow; Eio.Semaphore.release places) @@ fun () ->
    match handle flow addr with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> on_error (Eio.Exn.add_context e "handling connection from %a" Eio.Net.Sockaddr.pp addr)
  in
  let trouble e =
    let now = Eio.Time.now clock and last = Atomic.get told in
    if now -. last > told_every && Atomic.compare_and_set told last now then on_trouble e;
    Eio.Time.sleep clock pause
  in
  let rec accept ((socket, handle) as door) () =
    (match Eio.Net.accept ~sw socket with
     | flow, addr ->
       (* While all places are taken nobody else is accepted: the others wait in the kernel's queue and hold no open file here. *)
       Eio.Semaphore.acquire places;
       Eio.Fiber.fork ~sw (connection handle flow (plain addr))
     | exception (Eio.Cancel.Cancelled _ as e) -> raise e
     | exception e -> if not (has_left e) then trouble e);
    accept door ()
  in
  Eio.Fiber.first (fun () -> Eio.Fiber.all (List.map accept doors)) (fun () -> Eio.Promise.await stop)

let run ~domain_mgr ~domains ~clock ~places ~stop ~on_error ~on_trouble doors =
  let told = Atomic.make neg_infinity in
  let serve () = serve ~clock ~places ~stop ~on_error ~told ~on_trouble doors in
  Eio.Switch.run @@ fun sw ->
  for _ = 2 to domains do Eio.Fiber.fork ~sw (fun () -> Eio.Domain_manager.run domain_mgr serve) done;
  serve ()

(* ──── tests ──── *)

(* a listening socket that fails as often as it is told to, and then has one connection after the other *)
module Fake = struct
  type tag = [ `Generic | `Unix ]
  type t = { mutable failures : exn list; mutable taken : int }

  let accept t ~sw =
    match t.failures with
    | e :: rest -> t.failures <- rest; raise e
    | [] ->
      t.taken <- t.taken + 1;
      let ours, _ = Eio_unix.Net.socketpair_stream ~sw () in
      Eio.Fiber.yield ();
      ((ours :> tag Eio.Net.stream_socket_ty Eio.Resource.t), `Unix "")

  let close _ = ()
  let listening_addr _ = `Unix ""

  (* from Eio 1.4 on a socket has these as well *)
  let setsockopt _ _ _ = ()
  let getsockopt _ _ = invalid_arg "a fake has no options"
end [@@warning "-32"]

(* what it had to tell of *)
let%fixture troubles_ ?(failures = []) ~places handle test =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and fake = { Fake.failures; taken = 0 } and stop, tell_stop = Eio.Promise.create () and troubles = ref [] in
  let on_trouble e = troubles := e :: !troubles in
  let serve () =
    run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:1 ~clock ~places:(Eio.Semaphore.make places) ~stop ~on_error:raise ~on_trouble
      [ (Eio.Resource.T (fake, Eio.Net.Pi.listening_socket (module Fake)), fun _ _ -> handle ()) ]
  in
  Eio.Time.with_timeout_exn clock 5. (fun () -> Eio.Fiber.both serve (fun () -> test ~clock fake; Eio.Promise.resolve tell_stop ()));
  !troubles

let%test "when no more files can be open it is said once, and it goes on as soon as it can [budget 500ms: tries three times]" =
  let full = Eio.Exn.create (Eio.Exn.X (Eio_unix.Unix_error (Unix.EMFILE, "accept", ""))) and come = ref 0 in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles_ ~failures:[ full; full ] ~places:1 (fun () -> incr come) until_one_has_come = [ full ]

let%test "one that has left before its turn holds nobody up" =
  let left code = Eio_unix.Unix_error (code, "accept", "") and come = ref 0 in
  let failures = List.concat (List.init 50 (fun _ -> [ Eio.Net.err (Connection_reset (left ECONNRESET)); Eio.Exn.create (Eio.Exn.X (left ECONNABORTED)) ])) in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles_ ~failures ~places:1 (fun () -> incr come) until_one_has_come = []

let%test_unit "so many are taken as there are places, and the next one when one of them is free" =
  let go, let_go = Eio.Promise.create () and come = ref 0 in
  let test ~clock (fake : Fake.t) =
    let wait_for n = while !come < n do Eio.Time.sleep clock 0.001 done in
    wait_for 2;
    for _ = 1 to 20 do Eio.Fiber.yield () done;
    Hunt_unit.check "the third one waits, and the fourth is not even accepted" (!come = 2 && fake.taken = 3);
    Eio.Promise.resolve let_go ();
    wait_for 3
  in
  ignore (troubles_ ~places:2 (fun () -> incr come; Eio.Promise.await go) test)
