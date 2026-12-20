(* A report — anyone may flag a live listing ("this is a scam", "wrong salary"). It lands in the same
   moderation queue as new listings; a moderator either dismisses it or takes the listing down. *)

type reason = Scam | Wrong_info [@name "wrong-info"] | Offensive | Duplicate | Other [@@deriving model]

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

let reasons = [ Scam; Wrong_info; Offensive; Duplicate; Other ]

let reason_slug = function
  | Scam -> "scam" | Wrong_info -> "wrong-info" | Offensive -> "offensive" | Duplicate -> "duplicate" | Other -> "other"

let reason_label = function
  | Scam -> "Looks like a scam" | Wrong_info -> "Wrong or misleading details" | Offensive -> "Offensive"
  | Duplicate -> "Posted twice" | Other -> "Something else"

let reason_of_slug s = List.find_opt (fun r -> reason_slug r = s) reasons
