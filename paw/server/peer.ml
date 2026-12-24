(* The other side of one connection. All that goes there and comes from there passes here, below TLS, so that it can be seen whether
   it goes on. What counts is that, and not how long it takes: a phone with a bad connection may take an hour for a large file. But one
   that takes nothing at all would hold its place in the server, and all that its answer is made from, for as long as it likes. *)

exception Gone

type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type t = {
  socket : socket;
  mutable ahead : Cstruct.t; (* what has been looked at, and is still to be read *)
  mutable came : int;
  mutable taken : int;
  mutable sending : int;
}

let came t = t.came

(* Eio copies in pieces of 4 KB, and TLS sends each answer that way. Most have less than that, and the others go in few pieces. *)
let small = 4 * 1024
let large = 64 * 1024

module Counted = struct
  type nonrec t = t

  let read_methods = []

  let single_read t into =
    if Cstruct.is_empty t.ahead then begin
      let n = Eio.Flow.single_read t.socket into in
      t.came <- t.came + n;
      n
    end
    else begin
      let n = min (Cstruct.length t.ahead) (Cstruct.length into) in
      Cstruct.blit t.ahead 0 into 0 n;
      t.ahead <- Cstruct.shift t.ahead n;
      n
    end

  (* one that fails stays among those that are being sent: the socket takes nothing any more *)
  let single_write t what =
    t.sending <- t.sending + 1;
    let n = Eio.Flow.single_write t.socket what in
    t.sending <- t.sending - 1;
    t.taken <- t.taken + n;
    n

  let rec send t what = if not (Cstruct.is_empty what) then send t (Cstruct.shift what (single_write t [ what ]))

  let copy t ~src =
    let rec from piece =
      match Eio.Flow.single_read src piece with
      | exception End_of_file -> ()
      | n ->
        send t (Cstruct.sub piece 0 n);
        from (if n = small && Cstruct.length piece = small then Cstruct.create large else piece)
    in
    from (Cstruct.create small)

  let shutdown t what = Eio.Flow.shutdown t.socket what
end

let as_flow : (t, [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ]) Eio.Resource.handler =
  Eio.Resource.handler (H (Eio.Resource.Close, fun t -> Eio.Resource.close t.socket) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Counted)))

let flow t = Eio.Resource.T (t, as_flow)

let rec beginning t ~whole =
  let so_far = Cstruct.to_string t.ahead in
  if whole so_far then so_far
  else begin
    let more = Cstruct.create small in
    let n = Eio.Flow.single_read t.socket more in
    t.came <- t.came + n;
    t.ahead <- Cstruct.append t.ahead (Cstruct.sub more 0 n);
    beginning t ~whole
  end

let watched ~sw ~timeout socket =
  let t = { socket = (socket :> socket); ahead = Cstruct.empty; came = 0; taken = 0; sending = 0 } in
  let rec look before =
    Eio.Time.Timeout.sleep timeout;
    Eio.Time.Timeout.sleep timeout;
    let now = if t.sending > 0 then Some t.taken else None in
    if Option.is_some now && now = before then Eio.Switch.fail sw Gone else look now
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> look None; `Stop_daemon);
  t

(* ──── tests ──── *)

(* so many bytes are sent to one that takes at most [most] of them every [seconds] *)
let%fixture sending_ ?(size = 100_000) ~seconds ~most () =
  Fast_clock.run @@ fun ~timeout ~sleep ~now ->
  let module Slow = struct
    type t = unit
    let read_methods = []
    let single_read () _ = Eio.Fiber.await_cancel ()
    let single_write () what = sleep seconds; min most (Cstruct.lenv what)
    let copy () ~src:_ = ()
    let shutdown () _ = ()
  end in
  let socket = Eio.Resource.T ((), Eio.Resource.handler (H (Eio.Resource.Close, ignore) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Slow)))) in
  match Eio.Switch.run (fun sw -> Eio.Flow.copy_string (String.make size 'x') (flow (watched ~sw ~timeout:(timeout 30.) socket))) with
  | () -> `Has_all_after (now ())
  | exception Gone -> `Gone_after (now ())

let%test "one that takes a little now and then gets all of it, however long that is" = sending_ ~seconds:50. ~most:1_000 () = `Has_all_after 5_100.
let%test "one that takes nothing any more is gone after two minutes" = sending_ ~seconds:1e9 ~most:1_000 () = `Gone_after 120.
let%test "what is large goes in large pieces, for TLS sends all at once" = sending_ ~seconds:1. ~most:max_int () = `Has_all_after 3.

let%test_unit "what comes is counted, and one that is sent nothing may be silent" =
  let ended =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun outer ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw:outer () in
    let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 0.001 in
    match
      Eio.Switch.run @@ fun sw ->
      let peer = watched ~sw ~timeout ours and into = Cstruct.create 10 in
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.01;
      Eio.Flow.copy_string "hello" theirs;
      Hunt_unit.check "heard" (Eio.Flow.single_read (flow peer) into = 5 && Cstruct.to_string ~len:5 into = "hello");
      came peer
    with n -> n | exception Gone -> -1
  in
  Hunt_unit.check_eq "bytes" ~expected:"5" ~got:(string_of_int ended)

let%test_unit "one can look at how it begins, and nothing of that is lost" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
  let peer = watched ~sw ~timeout:(Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.) ours in
  let say () = Eio.Flow.copy_string "hel" theirs; Eio.Fiber.yield (); Eio.Flow.copy_string "lo you" theirs; Eio.Flow.shutdown theirs `Send in
  let look () =
    let first = beginning peer ~whole:(fun text -> String.length text >= 5) in
    Hunt_unit.check "enough of it" (String.length first >= 5 && String.starts_with ~prefix:first "hello you");
    Hunt_unit.check "the same once more" (beginning peer ~whole:(fun _ -> true) = first);
    let into = Cstruct.create 2 in
    Hunt_unit.check "and then all of it is read" (Eio.Flow.single_read (flow peer) into = 2 && Cstruct.to_string into ^ Eio.Flow.read_all (flow peer) = "hello you");
    Hunt_unit.check_eq "counted once" ~expected:"9" ~got:(string_of_int (came peer))
  in
  Eio.Fiber.both say look
