(* Home is the first pack of whoever is there, or founding one. *)
let access = signed_in

let get ~conn me = match Packs.of_user me with p :: _ -> Conn.redirect conn ("/p/" ^ p.id) | [] -> Conn.redirect conn "/new"
