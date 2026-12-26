(* the week's activity across the dens that a person reads: the dashboard's bars *)
let access = may Access.read

let query () =
  let since = Fur.now () -. Fur.Time.days 7 in
  Entry.query ~where:Entry.([%q at > since]) ~sort:Entry.([%sort at desc]) ()

let visible me =
  Access.patch me
    (let mine = List.map (fun (d : Den.t) -> d.id) (Den.where (Access.visible me)) in
     Entry.([%q List.mem den mine]))
