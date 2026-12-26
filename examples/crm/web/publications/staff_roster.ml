(* everybody who works the book, for the owner filter and the pickers *)
let access = may Access.read
let query () = Staff.query ~sort:Staff.([%sort handle asc]) ()
