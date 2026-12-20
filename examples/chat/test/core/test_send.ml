(* The send path through the real method: a fox's message lands stamped with their handle; a flood
   trips send_message's [@limit 10, 1.] — ten at once, then refused — and the bucket is per fox. *)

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
  let room = (call ~user:vix Create_room.create_room "Fox Hole").name in
  let send who body = call ~user:who Send_message.send_message (room, body, false) in
  check "a message lands stamped with its fox's handle" ((send vix "howl").author = "vix");
  for i = 2 to 10 do
    ignore (send vix (Printf.sprintf "howl %d" i))
  done;
  check "the eleventh in a burst is refused — slow down" (forbidden (fun () -> send vix "one too many"));
  check "the refused message was never stored" (Message.count [] = 10);
  check "the bucket is per fox: another still sends" ((send rua "yip").author = "rua")
