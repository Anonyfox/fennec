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

(* one board of a pack — (pack, board): who is looking at it *)
let of_board = Pulse.Publication.define "board.presence" ~params:Sift.(a2 string string)

let ttl = 45.
