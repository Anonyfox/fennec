(* Every den that is live, and every employer who has one. *)
let access = public

let pages () =
  let page = Paw.Sitemap.page in
  let live = Listing.where ~sort:Listing.([%sort published_at desc]) Listing.([%q status = Published]) in
  let orgs = List.sort_uniq compare (List.map (fun (l : Listing.t) -> l.org) live) in
  [ page ~changefreq:"hourly" "/"; page ~changefreq:"hourly" "/search" ]
  @ List.map (fun (l : Listing.t) -> page ~modified:l.published_at (Paths.Board.job_slug ~slug:l.slug)) live
  @ List.map (fun (o : Org.t) -> page (Paths.Board.orgs_slug ~slug:o.slug)) (Org.where Org.([%q List.mem id orgs]))

let get = Paw.Sitemap.serve pages
