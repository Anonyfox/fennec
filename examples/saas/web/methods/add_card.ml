(* a new card at the bottom of a column. It is there at once, with the rank that the server will give it *)
let access = signed_in
let call ~(column : string) ~(title : string) me : unit = ignore (Cards.add_card me column title)

let optimistic ~column ~title =
  match (Column.find_one Column.([%q id = column]), Names.check ~what:"card" title) with
  | Some c, Ok title ->
    let last = Card.where ~sort:Card.([%sort rank desc]) Card.([%q column = column]) in
    let rank = Rank.between (match last with x :: _ -> Some x.Card.rank | [] -> None) None in
    ignore (Card.create { id = ""; pack = c.pack; board = c.board; column; title; notes = ""; assignee = ""; due = ""; rank; created_at = Fur.now () })
  | _ -> ()
