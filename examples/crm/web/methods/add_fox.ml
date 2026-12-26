(* someone new at a den: their name, email and title *)
let access = signed_in
let call ~(den : string) ~(who : Person.t) me : unit = ignore (Book.add_fox me den who.name who.email who.title)
