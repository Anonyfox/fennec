(* one den, for its page. One that this person may not read is not found, and one that they no longer may is gone from the page *)
let access ~den = Access.reader_of den
let query ~(den : string) = Den.query ~where:Den.([%q id = den]) ()
let visible me = Access.visible me
