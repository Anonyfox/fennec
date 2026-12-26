(* Who is looking at a board right now — one row per member per board, refreshed by a heartbeat while the
   board is open and swept by the server once nobody refreshes it. *)

type t = {
  id : string;
  pack : string;
  board : string;
  user : string;
  handle : string;
  seen : float;
}
[@@deriving collection ~name:"presence"]

let () = [%index board; pack; seen]

let ttl = 45.
