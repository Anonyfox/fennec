(* What is typed into the list of todos before it is one of them. *)

type t = { text : string [@trim] [@non_empty] [@max_len 80] }
[@@deriving model]

let empty = { text = "" }
