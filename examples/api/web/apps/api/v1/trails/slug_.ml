let access = Caller.by_key

(** one trail + click stats + referrer tally *)
let get ~slug ~conn _key =
  Outside.with_trail slug conn @@ fun trail ->
  let origins = List.map (fun (host, clicks) -> (host, Bson.int clicks)) (Trails.origins slug) in
  Respond.bson conn (Bson.doc (Outside.trail trail @ [ ("referrers", Bson.doc origins) ]))

(** tombstone — 410 forever, slug stays reserved *)
let delete ~slug ~conn _key =
  Outside.with_trail slug conn @@ fun trail ->
  Trails.give_up trail;
  Conn.text ~status:204 conn ""
