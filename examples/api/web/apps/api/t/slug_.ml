(* What all of this is for. 301 says that it is for ever, so a browser asks only once. *)

let access = public

(** THE product: 301 to the target, click recorded async *)
let get ~slug ~conn () =
  Outside.with_trail slug conn @@ fun trail ->
  Trails.followed slug ~referrer:(Option.value (Paw.header conn "referer") ~default:"");
  Conn.redirect ~status:301 conn trail.url
