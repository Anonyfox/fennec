(* The send path through the real method: a fox's message lands stamped with their handle; a flood
   trips its [@limit 10, 1.] — ten at once, then refused — and the bucket is per fox. *)

module Pulse = Fennec.Pulse (* its module-init installs the method registrar *)
module Accounts = Fennec.Accounts

open Fennec_testing

let () =
  run ~db:":memory:" @@ fun () ->
  let acc = Accounts.current () in
  let fox name =
    match Accounts.create_user acc ~username:name ~password:"open-sesame" () with
    | Ok u -> u.id
    | Error e -> failwith (Accounts.string_of_error e)
  in
  let vix = fox "vix" and rua = fox "rua" in
  let room = (call ~user:vix (fun () -> Create_room.call ~name:"Fox Hole")).name in
  let send who body = call ~user:who (fun () -> Send_message.call ~room ~body ~slow:false) in
  check "a message lands stamped with its fox's handle" ((send vix "howl").author = "vix");
  for i = 2 to 10 do
    ignore (send vix (Printf.sprintf "howl %d" i))
  done;
  check "the eleventh in a burst is refused — slow down" (forbidden (fun () -> send vix "one too many"));
  check "the refused message was never stored" (Message.count [] = 10);
  check "the bucket is per fox: another still sends" ((send rua "yip").author = "rua");
  let reads who = sees ?user:who (fun () -> My_reads.live ()) in
  check "a fox has their own read stamps, and nobody else's" (List.for_all (fun (r : Read.t) -> r.user = rua) (reads (Some rua)) && List.length (reads (Some rua)) = 1);
  check "who is not in sees none" (forbidden (fun () -> reads None));
  let window limit = List.length (sees ~user:rua (fun () -> Messages_in_room.live ~room ~limit)) in
  check "a room's history is a window" (window 5 = 5 && window 50 = 11 && window 0 = 1)
