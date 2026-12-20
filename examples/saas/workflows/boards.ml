(* The tool's writes, part one: boards and columns. Every one starts by proving the caller may build in
   the pack (scoped.ml) — the pack is read from the record being changed, never trusted from the caller. *)

module Pulse = Fennec_pulse_app

exception Limit of string
exception Invalid of string

let named ~what s = match Names.check ~what s with Ok s -> s | Error why -> raise (Invalid why)

let default_columns = [ "To dig"; "Digging"; "Done" ]

let get id = match Board.find_one Board.([%q id = id]) with Some b -> b | None -> raise Scoped.Hidden

(* a new board, with the three columns every crew starts from. The plan decides whether there may be
   another (plan.ml — the same words the UI shows next to the disabled button) *)
let[@workflow] open_board ((uid : string), (pack : string), (name : string)) : Board.t * string =
  ignore (Scoped.require ~uid pack Access.build);
  let name = named ~what:"board" name in
  let p = match Pack.find_one Pack.([%q id = pack]) with Some p -> p | None -> raise Scoped.Hidden in
  let boards = Pulse.count Board.collection ~where:Board.([%q pack = pack]) () in
  (match Plan.can_add_board p ~boards with Ok () -> () | Error why -> raise (Limit why));
  let b = Board.create { id = ""; pack; name; created_at = Pulse.Schedule.now () } in
  List.iteri
    (fun i name -> ignore (Column.create { id = ""; pack; board = b.id; name; rank = float_of_int (i + 1) *. Rank.step }))
    default_columns;
  (b, Access.handle_of uid)

let[@workflow] add_column ((uid : string), (board : string), (name : string)) : Column.t =
  let b = get board in
  ignore (Scoped.require ~uid b.pack Access.build);
  let name = named ~what:"column" name in
  let last = Column.where ~sort:Column.([%sort rank desc]) Column.([%q board = board]) in
  let rank = Rank.between (match last with c :: _ -> Some c.rank | [] -> None) None in
  Column.create { id = ""; pack = b.pack; board; name; rank }
