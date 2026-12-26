(* How many there are of one thing in the pack; 0 takes it out. *)
let access = public

let post ~conn () =
  match Conn.body_param conn "slug" with
  | Some slug ->
    let qty = Option.value (Option.bind (Conn.body_param conn "qty") int_of_string_opt) ~default:0 in
    Conn.redirect ~status:303 (Pack.save (Pack.set slug qty (Pack.of_conn conn)) conn) "/cart"
  | None -> Conn.redirect ~status:303 conn "/cart"
