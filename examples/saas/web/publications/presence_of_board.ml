(* who is looking at a board. The board is asked for together with its pack, so the id of one in another pack finds nothing. *)
let access ~pack = Here.may Access.view pack

let query ~(pack : string) ~(board : string) =
  Presence.query ~where:Presence.([%q pack = pack && board = board]) ~sort:Presence.([%sort handle asc]) ()
