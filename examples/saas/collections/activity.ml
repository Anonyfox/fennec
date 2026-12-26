(* One line of a board's activity feed — "sable moved “Dig the vent” to Done". Written by the reactions in
   workflows/feed.ml after each change commits ([@after] hooks), never by the changes themselves; the
   weekly digest reads it too. [what] is the finished sentence (without the actor), so the feed and the
   digest render it as-is. *)

type t = {
  id : string;
  pack : string;
  board : string;
  who : string;  (* the actor's handle *)
  what : string;
  at : float;
}
[@@deriving collection ~name:"activity"]

let () = [%index board; pack]

(* one board of a pack — (pack, board): its recent activity *)
let of_board = Pulse.Publication.define "board.activity" ~params:Sift.(a2 string string)
