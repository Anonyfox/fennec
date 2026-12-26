(* how far a fox has read each room, for the badges: only their own *)
let access = signed_in
let query () = Read.query ()
let visible me = Read.([%q user = me])
