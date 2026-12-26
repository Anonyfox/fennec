(* the deals of a person's patch, or of the whole book *)
let access = may Access.read
let query () = Deal.query ()
let visible me = Access.patch me Deal.([%q owner = me])
