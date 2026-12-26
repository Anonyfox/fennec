(* the cards of a board, in each column from the top. The board is asked for together with its pack, so the id of one in another pack finds nothing. *)
let access ~pack = Here.may Access.view pack

let query ~(pack : string) ~(board : string) =
  Card.query ~where:Card.([%q pack = pack && board = board]) ~sort:Card.([%sort rank asc]) ()
