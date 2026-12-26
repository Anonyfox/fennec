let access ~slug = Caller.own_trail slug

(** one trail + click stats + referrer tally *)
let get ~slug ~conn trail =
  let origins = List.map (fun (host, clicks) -> (host, Bson.int clicks)) (Trails.origins slug) in
  Respond.bson conn (Bson.doc (Outside.trail trail @ [ ("referrers", Bson.doc origins) ]))

(** tombstone — 410 forever, slug stays reserved *)
let[@limit 20, 10.] delete ~conn trail =
  Trails.give_up trail;
  Conn.text ~status:204 conn ""
