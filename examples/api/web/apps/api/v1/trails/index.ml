let access = Caller.by_key

type t = {
  url : string; [@trim] [@non_empty] [@url] [@max_len 2048]
  slug : string option; [@slug] [@max_len 64]  (* without one, we choose it *)
}
[@@deriving model]

(** shorten {url, slug?} — 201 + Location, 409 on collision *)
let post conn =
  match Action.json codec conn with
  | Error mistakes -> Respond.errors conn mistakes
  | Ok { url; slug } -> (
    match Trails.lay ~key_id:(Caller.key_id conn) ~url slug with
    | exception Trails.Taken -> Respond.error ~status:409 conn "slug already taken"
    | trail ->
      let conn = Paw.set_header "location" (Paths.Api.t_slug ~slug:trail.slug) conn in
      Respond.bson ~status:201 conn (Bson.doc (Outside.trail trail)))

(** list trails, newest first *)
let get conn =
  let trails = Trail.(where ~sort:[%sort created_at desc] [%q deleted = false]) in
  Respond.bson conn (Bson.doc [ ("trails", Bson.array (List.map (fun trail -> Bson.doc (Outside.trail trail)) trails)) ])
