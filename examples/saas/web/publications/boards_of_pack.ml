(* the boards of a pack *)
let access ~pack = Here.may Access.view pack
let query ~(pack : string) = Board.query ~where:Board.([%q pack = pack]) ~sort:Board.([%sort created_at asc]) ()
