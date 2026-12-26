(* the people of one den *)
let access ~den = Access.reader_of den
let query ~(den : string) = Fox.query ~where:Fox.([%q den = den]) ~sort:Fox.([%sort name asc]) ()
let visible me = Access.patch me Fox.([%q owner = me])
