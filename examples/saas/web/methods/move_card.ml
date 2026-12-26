(* Drops a card into a column, just above [before] ("" = at the bottom). It moves the instant it is dropped, by the same [Rank] arithmetic as
   the server's. Every other packmate sees it move when the server commits. *)
let access = signed_in
let call ~(card : string) ~(to_column : string) ~(before : string) me : unit = ignore (Cards.move_card me card to_column before)

let optimistic ~card ~to_column ~before =
  match Card.find_one Card.([%q id = card]) with
  | None -> ()
  | Some c ->
    let others = Card.where ~sort:Card.([%sort rank asc]) Card.([%q column = to_column]) |> List.filter (fun (x : Card.t) -> x.id <> card) in
    let before_rank =
      if before = "" then None else Option.map (fun (x : Card.t) -> x.rank) (List.find_opt (fun (x : Card.t) -> x.id = before) others)
    in
    let above, below = Rank.slot (List.map (fun (x : Card.t) -> x.rank) others) before_rank in
    ignore (Card.save { c with column = to_column; rank = Rank.between above below })
