(* the people of a person's patch, or of the whole book *)
let access = may Access.read
let query () = Fox.query ()
let visible me = Access.patch me Fox.([%q owner = me])
