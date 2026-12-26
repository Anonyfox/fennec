(* every den, for every fox who is in *)
let access = signed_in
let query () = Room.query ~sort:Room.([%sort name asc]) ()
