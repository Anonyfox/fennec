(* What browser_box.mlx asks for once it is in the browser. *)
let access = public

let get ~conn () = Conn.text conn "fetched live in the browser 🌐"
