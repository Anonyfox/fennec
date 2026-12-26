(* Any signed-in fox opens a den. Names are slugs ("Fox Hole" → "fox-hole") and unique: creating an existing one just returns it. *)
let access = signed_in

let call ~(name : string) _me : Room.t =
  let wanted = Room.slug name in
  match Room.(find_one [%q name = wanted]) with
  | Some room -> room
  | None -> Room.create { Room.id = ""; name = wanted; created_at = Fur.now (); last_at = 0. }

let optimistic ~name = Room.create { Room.id = ""; name = Room.slug name; created_at = Fur.now (); last_at = 0. }
