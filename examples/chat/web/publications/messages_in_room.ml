(* A room's history is a WINDOW, the newest [limit] messages: "older messages" is the same publication with a bigger one.
   A room is for everybody who has signed in. *)
let access ~room:_ = signed_in ()

let query ~(room : string) ~(limit : int) =
  Message.query ~where:Message.([%q room = room]) ~sort:Message.([%sort at desc, id desc]) ~limit:(max 1 (min limit 500)) ~total:true ()
