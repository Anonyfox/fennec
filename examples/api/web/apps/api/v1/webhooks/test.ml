let access = Caller.by_key

(** fire a sample signed delivery *)
let post conn =
  let hooks = Webhooks.of_key (Caller.key_id conn) in
  List.iter Webhooks.test hooks;
  Respond.bson ~status:202 conn (Bson.doc [ ("queued", Bson.int (List.length hooks)) ])
