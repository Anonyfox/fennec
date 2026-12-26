let access = Caller.by_key

type t = {
  url : string; [@trim] [@non_empty] [@url] [@max_len 2048]
  slug : string option; [@slug] [@max_len 64]  (* without one, we choose it *)
}
[@@deriving model]

(** shorten {url, slug?} — 201 + Location, 409 on collision *)
let[@limit 20, 10.] post ~conn key { url; slug } =
  match Trails.lay ~key_id:key.id ~url slug with
  | exception Trails.Taken -> refuse ~status:409 "slug already taken"
  | trail ->
    let conn = Conn.set_header conn "location" (Paths.Api.t_slug ~slug:trail.slug) in
    Respond.bson ~status:201 conn (Bson.doc (Outside.trail trail))

(** list your trails, newest first *)
let get ~conn key =
  let key_id = key.id in
  let trails = Trail.(where ~sort:[%sort created_at desc] [%q key_id = key_id && deleted = false]) in
  Respond.bson conn (Bson.doc [ ("trails", Bson.array (List.map (fun trail -> Bson.doc (Outside.trail trail)) trails)) ])
