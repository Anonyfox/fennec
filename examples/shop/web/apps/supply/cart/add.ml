(* Into the pack, then back to the product, which says so. *)
let access = public

let post ~conn () =
  match Conn.body_param conn "slug" with
  | Some slug when Product.find_one Product.([%q slug = slug]) <> None ->
    let qty = Option.value (Option.bind (Conn.body_param conn "qty") int_of_string_opt) ~default:1 in
    let conn = Pack.save (Pack.add slug (max 1 qty) (Pack.of_conn conn)) conn in
    Conn.redirect ~status:303 conn (Paths.Supply.gear_slug ~slug ^ "?added=1")
  | _ -> Conn.redirect ~status:303 conn "/cart"
