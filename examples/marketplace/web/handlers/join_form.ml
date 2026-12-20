(* What joining asks: an email and a password, which side of the board you are on, and — for an
   employer — the organization's name (checked in [submit]: required only for that side). *)
type t = {
  email : string; [@trim] [@non_empty] [@email] [@max_len 120]
  password : string; [@min_len 8] [@max_len 200]
  kind : string; [@one_of [ "seeker"; "employer" ]]
  org_name : string; [@trim] [@max_len 80]
}
[@@deriving model]
