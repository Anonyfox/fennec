(* The pack's profile: its name. *)
type t = { name : string [@trim] [@non_empty "Give the pack a name"] [@max_len (120, "Keep the pack under 120 characters")] }
[@@deriving model]
