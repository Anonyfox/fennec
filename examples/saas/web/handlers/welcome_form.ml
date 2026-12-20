(* Step two of onboarding: up to two packmates' addresses — both optional. *)
type t = {
  first : string; [@trim] [@max_len 120]
  second : string; [@trim] [@max_len 120]
}
[@@deriving model]
