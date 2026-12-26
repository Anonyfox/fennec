(* what one den might buy, the newest first *)
let access ~den = Access.reader_of den
let query ~(den : string) = Deal.query ~where:Deal.([%q den = den]) ~sort:Deal.([%sort created_at desc]) ()
let visible me = Access.patch me Deal.([%q owner = me])
