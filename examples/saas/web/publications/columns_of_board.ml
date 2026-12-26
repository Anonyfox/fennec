(* the columns of a board, from the left. The board is asked for together with its pack, so the id of one in another pack finds nothing. *)
let access ~pack = Here.may Access.view pack

let query ~(pack : string) ~(board : string) =
  Column.query ~where:Column.([%q pack = pack && board = board]) ~sort:Column.([%sort rank asc]) ()
