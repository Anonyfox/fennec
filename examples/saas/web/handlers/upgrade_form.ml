(* Asking for Pro asks nothing more — the pack is in the URL. *)
type t = { plan : string [@one_of [ "pro" ]] } [@@deriving model]
