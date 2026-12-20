(* Inviting someone: their address and the role they join with. *)
type t = {
  email : string; [@trim] [@non_empty "Whose email?"] [@email "That doesn't look like an email address"] [@max_len 120]
  role : string; [@one_of [ "alpha"; "builder"; "scout" ]]
}
[@@deriving model]
