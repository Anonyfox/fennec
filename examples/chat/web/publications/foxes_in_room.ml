(* who is in this room, and who types. A room is for everybody who has signed in *)
let access ~room:_ = signed_in ()
let query ~(room : string) = Presence.query ~where:Presence.([%q room = room]) ~sort:Presence.([%sort user asc]) ()
