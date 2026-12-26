(* One chat message. [author] is the sender's handle, stamped by the server from the caller's account
   (an optimistic copy carries "" until the server's write replaces it). *)
type t = {
  id : string;
  room : string;
  author : string;
  body : string;  [@trim] [@non_empty] [@max_len 2000]
  at : float;
}
[@@deriving collection ~name:"messages"]

let () = [%index room]

(* a room's history, newest first: (room, how many) — "load older" re-subscribes with a bigger number *)
let in_room = Pulse.Publication.define "room.messages" ~params:Sift.(a2 string int)
