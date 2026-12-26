(* "I'm here" (every 15 s while a room is open) and "I'm typing" (as keys go down): the caller's one presence row of the room *)
let access = signed_in

let call ~(room : string) ~(typing : bool) me : unit =
  let user = Who.handle me in
  let now = Fur.now () in
  let typing_until = if typing then now +. 4. else 0. in
  match Presence.(find_one [%q room = room && user = user]) with
  | Some p -> ignore (Presence.save { p with seen = now; typing_until })
  | None -> ignore (Presence.create { Presence.id = ""; room; user; seen = now; typing_until })
