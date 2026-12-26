(* who is in a pack, for everybody in it *)
let access ~pack = Here.may Access.view pack
let query ~(pack : string) = Mate.query ~where:Mate.([%q pack = pack]) ~sort:Mate.([%sort handle asc]) ()
