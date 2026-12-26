let access = Caller.by_key

(** fire a sample signed delivery *)
let post ~conn key =
  let hooks = Webhooks.of_key key.id in
  List.iter Webhooks.test hooks;
  Respond.bson ~status:202 conn (Bson.doc [ ("queued", Bson.int (List.length hooks)) ])
