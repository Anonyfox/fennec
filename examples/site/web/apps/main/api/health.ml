(* Whether the server is there. *)
let access = public

let get ~conn () = Conn.json conn {|{"ok":true,"app":"main"}|}
