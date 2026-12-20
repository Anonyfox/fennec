(* A deal — something a den might buy, moving through the pipeline:

     sniffing → visited → offer → won | lost

   [value] is in water-coins (whole coins). [touched_at] is the last time a person did anything to it
   (a stage move, a note on its den) — what "stale" is measured against; [nudged_at] is when the stale
   nudge last mailed its owner about it, so a deal is nagged about once per stretch of silence, not
   every morning. Owner and den name are copied in for the tables, like a den's. *)

type stage = Sniffing | Visited | Offer | Won | Lost [@@deriving model]

type t = {
  id : string;
  den : string;
  den_name : string;
  title : string; [@trim] [@non_empty "A deal needs a title"] [@max_len (80, "Keep the title under 80 characters")]
  stage : stage;
  value : int; [@min (0, "A deal can't be worth less than nothing")]
  owner : string;
  owner_handle : string;
  touched_at : float;
  nudged_at : float;
  created_at : float;
}
[@@deriving collection ~name:"deals"]

let () = [%index den; owner; stage; touched_at]

let stages = [ Sniffing; Visited; Offer; Won; Lost ]
let stage_slug = function Sniffing -> "sniffing" | Visited -> "visited" | Offer -> "offer" | Won -> "won" | Lost -> "lost"
let stage_of_slug s = List.find_opt (fun x -> stage_slug x = s) stages
let stage_label = function Sniffing -> "Sniffing" | Visited -> "Visited" | Offer -> "Offer" | Won -> "Won" | Lost -> "Lost"
let is_open = function Won | Lost -> false | Sniffing | Visited | Offer -> true

let day = 86_400.

(* fourteen days without a touch, still open *)
let stale_after = 14. *. day
let is_stale ~now d = is_open d.stage && now -. d.touched_at > stale_after

(* stale AND not nudged since it went quiet — the ones the morning mail is about *)
let wants_nudge ~now d = is_stale ~now d && d.nudged_at < d.touched_at

let days_quiet ~now d = int_of_float ((now -. d.touched_at) /. day)

(* 12500 → "12,500" *)
let coins n =
  let s = string_of_int (abs n) in
  let len = String.length s in
  let b = Buffer.create (len + 4) in
  String.iteri (fun i c -> if i > 0 && (len - i) mod 3 = 0 then Buffer.add_char b ','; Buffer.add_char b c) s;
  (if n < 0 then "-" else "") ^ Buffer.contents b
