(* Whether the server is there. *)
let get conn = Conn.json conn {|{"ok":true,"app":"main"}|}
