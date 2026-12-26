(* What happened at one den, the newest first. A line does not know whose den it is, so it is the den that is asked for: one that this person
   may not read is not found. *)
let access ~den = Access.reader_of den
let query ~(den : string) = Entry.query ~where:Entry.([%q den = den]) ~sort:Entry.([%sort at desc]) ~limit:200 ()
