(* A column of a board ("Dig", "Line the walls", "Done"). Columns are ordered by [rank] like cards. *)

type t = {
  id : string;
  pack : string;
  board : string;
  name : string; [@trim] [@non_empty] [@max_len 40]
  rank : float;
}
[@@deriving collection ~name:"columns"]

let () = [%index board; pack]
