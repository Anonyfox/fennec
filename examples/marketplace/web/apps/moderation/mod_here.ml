(* The request a desk page is rendering (static app — server-only pages read it directly). *)

let conn () = Paw.Conn.current ()
let csrf () = match conn () with Some c -> Fennec.Fur.Handler.csrf_field c | None -> Fur.text ""
let who () = match Option.bind (conn ()) Fennec.Accounts.user_id with Some u -> Access.label_of u | None -> ""
let on_login () = Option.map Paw.Conn.path (conn ()) = Some "/login"

(* "3 h" / "2 d" — how long something has waited *)
let waited ~now t =
  let h = int_of_float ((now -. t) /. 3600.) in
  if h < 1 then "just now" else if h < 48 then Printf.sprintf "%d h" h else Printf.sprintf "%d d" (h / 24)
