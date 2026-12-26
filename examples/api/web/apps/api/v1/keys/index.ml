let access = Caller.by_root

type t = { name : string [@trim] [@non_empty] [@max_len 80] } [@@deriving model]

(** mint an API key (shown once) *)
let post ~conn () =
  match Action.json codec conn with
  | Error mistakes -> Respond.errors conn mistakes
  | Ok { name } ->
    let key, stored = Api_keys.make ~name in
    Respond.bson ~status:201 conn (Bson.doc (("key", Bson.str key) :: Outside.key stored))

(** list keys (prefixes only) *)
let get ~conn () =
  let keys = Api_key.all ~sort:Api_key.([%sort created_at desc]) () in
  Respond.bson conn (Bson.doc [ ("keys", Bson.array (List.map (fun key -> Bson.doc (Outside.key key)) keys)) ])
