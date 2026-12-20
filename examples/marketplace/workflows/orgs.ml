(* The employer side's profile. An employer account opens its org when it joins (one per account — the
   unique [owner] index enforces it); editing it re-snapshots the name onto the org's listings, so the
   cards and search never show a stale name. *)

let[@workflow] open_ ((uid : string), (name : string), (contact : string)) : Org.t =
  match Access.org_of uid with
  | Some o -> o
  | None ->
    Org.create
      { id = ""; slug = Posting.slugify name (* a short random tail too: names repeat *); name; about = ""; website = ""; contact; owner = uid;
        created_at = Fennec_pulse_app.Schedule.now () }

type profile = { name : string; about : string; website : string; contact : string }

let[@workflow] update ((uid : string), (p : profile)) : Org.t =
  match Access.org_of uid with
  | None -> Fennec.not_found ()
  | Some o ->
    let o = Org.save { o with name = p.name; about = p.about; website = p.website; contact = p.contact } in
    let oid = o.id in
    Listing.where Listing.([%q org = oid])
    |> List.iter (fun (l : Listing.t) -> if l.org_name <> o.name then ignore (Listing.save { l with org_name = o.name }));
    o
