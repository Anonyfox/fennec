(* What came in is put on the shelf. *)
let access = signed_in

let post ~conn _shopkeeper =
  let slug = Option.value (Conn.body_param conn "slug") ~default:"" in
  let n = Option.value (Option.bind (Conn.body_param conn "n") int_of_string_opt) ~default:0 in
  match Shelf.restock slug n with
  | p -> Fennec.Fur.Handler.redirect ~status:303 ~flash:(Printf.sprintf "%s: %d on the shelf" p.name p.stock) conn "/stock"
  | exception Failure _ -> Conn.redirect ~status:303 conn "/stock"
