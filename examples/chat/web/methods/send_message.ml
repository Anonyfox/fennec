(* The message is on the page the instant it is sent, by nobody ("you") until the server's copy with the real author and time takes its place.
   [slow] shows exactly that in a dev build, with ?slow=1 (see [Who.dev_delay]). A burst of 10 is fine, a flood is refused. *)
let access = signed_in

let[@limit 10, 1.] call ~(room : string) ~(body : string) ~(slow : bool) me : Message.t =
  Who.dev_delay slow;
  let at = Fur.now () in
  Rooms.touch room at;
  (* your own message is read by definition: no badge for what you just sent *)
  Read.stamp ~user:me room at;
  Message.create { Message.id = ""; room; author = Who.handle me; body; at }

let optimistic ~room ~body =
  let at = Fur.now () in
  Rooms.touch room at;
  Read.stamp room at;
  Message.create { Message.id = ""; room; author = ""; body; at }
