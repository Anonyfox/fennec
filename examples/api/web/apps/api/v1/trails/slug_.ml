let access = Caller.by_key

(** one trail + click stats + referrer tally *)
let get ~slug ~conn _key =
  let trail = Outside.found slug in
  let origins = List.map (fun (host, clicks) -> (host, Bson.int clicks)) (Trails.origins slug) in
  Respond.bson conn (Bson.doc (Outside.trail trail @ [ ("referrers", Bson.doc origins) ]))

(** tombstone — 410 forever, slug stays reserved *)
let[@limit 20, 10.] delete ~slug ~conn _key =
  Trails.give_up (Outside.found slug);
  Conn.text ~status:204 conn ""
