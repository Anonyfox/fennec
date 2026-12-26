(* What there is to say about the site. The codec that [@@deriving model] makes of the type reads and writes it on both sides. *)

type t = {
  name : string;       [@non_empty]
  tagline : string;
  stars : int;         [@min 0]
}
[@@deriving model]

let empty = { name = "Fennec"; tagline = "…"; stars = 0 }
let current = { name = "Fennec"; tagline = "OCaml, end to end."; stars = 1280 }
