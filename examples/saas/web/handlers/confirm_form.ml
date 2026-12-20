(* The danger zone's one field: the pack's name, typed out. *)
type t = { confirm : string [@trim] } [@@deriving model]
