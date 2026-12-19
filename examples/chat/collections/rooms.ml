(* Room verbs used by both a method's server body and its optimistic slot (so they live with the
   collections, which both sides link). *)

(* a new message landed in [name] at [at]: bump the room's [last_at] (what unread badges compare) *)
let touch name at =
  let n = name in
  match Room.(find_one [%q name = n]) with
  | Some r when at > r.Room.last_at -> ignore (Room.save { r with last_at = at })
  | _ -> ()
