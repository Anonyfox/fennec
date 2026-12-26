(* A room's history is a WINDOW, the newest [limit] messages: "older messages" is the same publication with a bigger one. *)
let access = signed_in

let query ~(room : string) ~(limit : int) =
  Message.query ~where:Message.([%q room = room]) ~sort:Message.([%sort at desc, id desc]) ~limit:(max 1 (min limit 500)) ~total:true ()
