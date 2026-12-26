(* Home is the first pack of whoever is there, or founding one. *)
let access = signed_in

let get conn = match Packs.of_user (Accounts.signed_in ~conn ()) with p :: _ -> Conn.redirect conn ("/p/" ^ p.id) | [] -> Conn.redirect conn "/new"
