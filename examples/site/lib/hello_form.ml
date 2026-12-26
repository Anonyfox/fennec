(* What both forms that say hello ask, the one that the server draws (apps/main/hello.mlx) and the one that lives in the browser
   (components/forms/name_form.mlx). The rules stand here once: they check on the server, in the browser while one types, and are what the input
   says of itself in HTML. *)

type t = { name : string [@trim] [@non_empty] [@max_len 40] }
[@@deriving model]

let empty = { name = "" }
