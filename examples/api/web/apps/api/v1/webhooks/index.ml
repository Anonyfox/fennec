let access = Caller.by_key

type t = {
  url : string; [@trim] [@non_empty] [@url] [@max_len 2048]
  every_n : int; [@min 1] [@default 1]
}
[@@deriving model]

(** register a click consumer {url, every_n?} — secret shown once *)
let post ~conn key =
  match Action.json codec conn with
  | Error mistakes -> Respond.errors conn mistakes
  | Ok { url; every_n } ->
    let hook = Webhooks.register ~key_id:key.id ~url ~every_n in
    Respond.bson ~status:201 conn (Bson.doc (Outside.hook hook @ [ ("secret", Bson.str hook.secret) ]))

(** list webhooks (secrets redacted) *)
let get ~conn key =
  let hooks = Webhooks.of_key key.id in
  Respond.bson conn (Bson.doc [ ("webhooks", Bson.array (List.map (fun hook -> Bson.doc (Outside.hook hook)) hooks)) ])
