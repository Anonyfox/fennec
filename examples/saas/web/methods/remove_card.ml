(* takes a card off the board *)
let access = signed_in
let call ~(card : string) me : unit = ignore (Cards.remove_card me card)
let optimistic ~card = match Card.find_one Card.([%q id = card]) with Some c -> Card.delete c | None -> ()
