(* the packs somebody belongs to, for the switcher *)
let access = signed_in
let query () = Pack.query ~sort:Pack.([%sort name asc]) ()

let visible me =
  let mine = List.map (fun (p : Pack.t) -> p.id) (Packs.of_user me) in
  Pack.([%q List.mem id mine])
