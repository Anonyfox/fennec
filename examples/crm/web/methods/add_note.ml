(* A note on a den's timeline (markdown-lite, collections/mdlite.ml). It touches the den's open deals, so it is also how a rep tells the stale nudge
   "I'm on it". *)
let access = signed_in
let call ~(den : string) ~(text : string) me : unit = ignore (Book.add_note me den text)
