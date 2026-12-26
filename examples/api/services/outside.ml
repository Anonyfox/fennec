(* What is seen from outside: these fields and no others, whatever is stored. *)

let key (k : Api_key.t) =
  [ ("id", Bson.str k.id); ("name", Bson.str k.name); ("prefix", Bson.str k.prefix); ("created_at", Bson.str k.created_at); ("revoked", Bson.bool k.revoked) ]

let trail (t : Trail.t) =
  [ ("slug", Bson.str t.slug); ("url", Bson.str t.url); ("short", Bson.str (Paths.Api.t_slug ~slug:t.slug)); ("created_at", Bson.str t.created_at);
    ("clicks", Bson.int t.clicks); ("last_click", Bson.str t.last_click) ]

let hook (h : Hook.t) = [ ("id", Bson.str h.id); ("url", Bson.str h.url); ("every_n", Bson.int h.every_n); ("created_at", Bson.str h.created_at) ]

(* 404 is what never was, 410 what is gone for good *)
let found slug =
  match Trails.find slug with
  | None -> Fennec.refuse ~status:404 "no such trail"
  | Some { deleted = true; _ } -> Fennec.refuse ~status:410 "trail deleted"
  | Some trail -> trail
