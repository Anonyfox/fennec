(* What all of this is for. 301 says that it is for ever, so a browser asks only once. *)

let access = public

(** THE product: 301 to the target, click recorded async *)
let[@limit 100, 50.] get ~slug ~conn () =
  let trail = Outside.found slug in
  Trails.followed slug ~referrer:(Option.value (Paw.header conn "referer") ~default:"");
  Conn.redirect ~status:301 conn trail.url
