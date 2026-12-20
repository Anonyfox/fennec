(* The tool's writes, part two: cards. Each returns what the activity feed needs (feed.ml reacts to them
   [@after] they commit) — the card, and the actor's handle. *)

module Pulse = Fennec_pulse_app

exception Invalid of string

let titled s = match Names.check ~what:"card" s with Ok s -> s | Error why -> raise (Invalid why)
let max_notes = 4000

let get id = match Card.find_one Card.([%q id = id]) with Some c -> c | None -> raise Scoped.Hidden
let column id = match Column.find_one Column.([%q id = id]) with Some c -> c | None -> raise Scoped.Hidden

(* the other cards of a column, in order *)
let ranks_in col ~except =
  Card.where ~sort:Card.([%sort rank asc]) Card.([%q column = col])
  |> List.filter (fun (c : Card.t) -> c.id <> except)

(* re-space a column whose gaps got too thin to split (rank.ml) — rare; same transaction as the move *)
let respace col ~except =
  List.iter2 (fun (c : Card.t) r -> ignore (Card.save { c with rank = r })) (ranks_in col ~except)
    (Rank.respaced (List.length (ranks_in col ~except)))

(* the rank for a card landing in [col] just above [before] ("" = at the end) *)
let rank_for col ~before ~except =
  let ranks () = List.map (fun (c : Card.t) -> c.rank) (ranks_in col ~except) in
  let before_rank = if before = "" then None else Some (get before).rank in
  let above, below = Rank.slot (ranks ()) before_rank in
  if Rank.needs_respace above below then (
    respace col ~except;
    let before_rank = if before = "" then None else Some (get before).rank in
    let above, below = Rank.slot (ranks ()) before_rank in
    Rank.between above below)
  else Rank.between above below

let[@workflow] add_card ((uid : string), (col : string), (title : string)) : Card.t * string =
  let c = column col in
  ignore (Scoped.require ~uid c.pack Access.build);
  let title = titled title in
  let rank = rank_for col ~before:"" ~except:"" in
  let card =
    Card.create
      { id = ""; pack = c.pack; board = c.board; column = col; title; notes = ""; assignee = ""; due = ""; rank;
        created_at = Pulse.Schedule.now () }
  in
  (card, Access.handle_of uid)

(* move a card to [to_column] (any column of the SAME board), just above [before] ("" = to the end) *)
let[@workflow] move_card ((uid : string), (card : string), (to_column : string), (before : string)) :
    Card.t * string * string * string =
  let c = get card in
  ignore (Scoped.require ~uid c.pack Access.build);
  let target = column to_column in
  if target.board <> c.board then raise Scoped.Hidden;
  if before <> "" && (get before).column <> to_column then raise (Invalid "That spot is in another column");
  let from = (column c.column).name in
  let moved = Card.save { c with column = to_column; rank = rank_for to_column ~before ~except:card } in
  (moved, from, target.name, Access.handle_of uid)

(* the card's details: title, notes, who's on it, when it's due. Returns the card before AND after, so the
   feed can say what changed *)
let[@workflow] edit_card
    ((uid : string), (card : string), (title : string), (notes : string), (assignee : string), (due : string)) :
    Card.t * Card.t * string =
  let c = get card in
  ignore (Scoped.require ~uid c.pack Access.build);
  let title = titled title in
  if String.length notes > max_notes then raise (Invalid (Printf.sprintf "Keep the notes under %d characters" max_notes));
  if assignee <> "" && Scoped.role ~uid:assignee c.pack = None then raise (Invalid "Only a packmate can take a card");
  if not (Card.valid_due due) then raise (Invalid "A due date is a day, like 2026-12-24");
  let after = Card.save { c with title; notes; assignee; due } in
  (c, after, Access.handle_of uid)

let[@workflow] remove_card ((uid : string), (card : string)) : Card.t * string =
  let c = get card in
  ignore (Scoped.require ~uid c.pack Access.build);
  ignore (Pulse.remove Card.collection ~where:Card.([%q id = card]));
  (c, Access.handle_of uid)
