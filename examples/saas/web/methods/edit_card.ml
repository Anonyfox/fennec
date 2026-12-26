(* a card's details: title, notes, who is on it, when it is due *)
let access = signed_in

let call ~(card : string) ~(title : string) ~(notes : string) ~(assignee : string) ~(due : string) me : unit =
  ignore (Cards.edit_card me card title notes assignee due)

let optimistic ~card ~title ~notes ~assignee ~due =
  match (Card.find_one Card.([%q id = card]), Names.check ~what:"card" title) with
  | Some c, Ok title when Card.valid_due due -> ignore (Card.save { c with title; notes; assignee; due })
  | _ -> ()
