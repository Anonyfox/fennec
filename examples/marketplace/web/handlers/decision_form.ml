(* A moderator's decision on one den, and the reason (required to send back or take down — the state
   machine refuses a move without one, and the reason is emailed to the employer). *)
type t = {
  decision : string; [@one_of [ "approve"; "reject"; "take-down" ]]
  reason : string; [@trim] [@max_len 600]
}
[@@deriving model]
