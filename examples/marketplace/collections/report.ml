(* A report — anyone may flag a live listing ("this is a scam", "wrong salary"). It lands in the same
   moderation queue as new listings; a moderator either dismisses it or takes the listing down. *)

type reason =
  | Scam [@label "Looks like a scam"]
  | Wrong_info [@name "wrong-info"] [@label "Wrong or misleading details"]
  | Offensive
  | Duplicate [@label "Posted twice"]
  | Other [@label "Something else"]
[@@deriving model]

type t = {
  id : string;
  listing : string;
  reason : reason;
  detail : string; [@trim] [@max_len 600]
  reporter : string;
  created_at : float;
  resolved : bool;
  resolution : string;
}
[@@deriving collection ~name:"reports"]

let () = [%index listing; resolved]
