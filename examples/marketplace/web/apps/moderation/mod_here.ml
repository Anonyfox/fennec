(* The request a desk page is rendering (static app — server-only pages read it directly). *)

let who () = match Fennec.Accounts.me () with Some u -> Access.label_of u | None -> ""
let on_login () = Fur.pathname () = "/login"

(* "3 h" / "2 d" — how long something has waited *)
let waited ~now t =
  let h = int_of_float ((now -. t) /. 3600.) in
  if h < 1 then "just now" else if h < 48 then Printf.sprintf "%d h" h else Printf.sprintf "%d d" (h / 24)
