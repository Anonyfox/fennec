(* A card's editable details, as the board sends them in one edit_card call. *)
type t = { card : string; title : string; notes : string; assignee : string; due : string } [@@deriving model]
