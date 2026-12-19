(* What signing up asks: an email (the address orders are confirmed to) and a password. *)
type t = {
  email : string; [@trim] [@non_empty] [@email] [@max_len 120]
  password : string; [@min_len 8] [@max_len 200]
}
[@@deriving model]
