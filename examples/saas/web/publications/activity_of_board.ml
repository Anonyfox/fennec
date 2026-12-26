(* what happened lately on a board. The board is asked for together with its pack, so the id of one in another pack finds nothing. *)
let access ~pack = Here.may Access.view pack

let query ~(pack : string) ~(board : string) =
  Activity.query ~where:Activity.([%q pack = pack && board = board]) ~sort:Activity.([%sort at desc]) ~limit:30 ()
