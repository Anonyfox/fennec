(* Who is in a room right now — EPHEMERAL data: a client heartbeat refreshes [seen] (and [typing_until]
   while typing); a server sweep removes rows nobody refreshed. It is a collection anyway because it
   rides the same live pipeline as the messages: one file in web/publications/, done. One row per (room, user). *)
type t = {
  id : string;
  room : string;
  user : string;
  seen : float;
  typing_until : float;
}
[@@deriving collection ~name:"presence"]

let () = [%index room]

(* how long a row counts as present without a heartbeat (the client beats every 15 s) *)
let ttl = 40.
