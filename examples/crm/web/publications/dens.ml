(* the dens a person may read: everyone's, or their own *)
let access = may Access.read
let query () = Den.query ()
let visible me = Access.visible me
