(* The activity feed — REACTIONS, not part of the changes: each [@after] hook runs once its workflow has
   committed (never for one that rolled back) and writes one line, "<who> <what>". The board's feed
   streams them live; the Monday digest reads them back. Re-ordering a card inside its own column is not
   news, so it writes nothing. *)

module Pulse = Fennec.Pulse

let note ~pack ~board ~who what = ignore (Activity.create { id = ""; pack; board; who; what; at = Pulse.Schedule.now () })

let quoted s = "“" ^ s ^ "”"

let[@after Boards.open_board] opened (((b : Board.t), (who : string))) = note ~pack:b.pack ~board:b.id ~who "opened the board"

let[@after Cards.add_card] added (((c : Card.t), (who : string))) =
  note ~pack:c.pack ~board:c.board ~who ("added " ^ quoted c.title)

let[@after Cards.move_card] moved (((c : Card.t), (from : string), (to_ : string), (who : string))) =
  if from <> to_ then note ~pack:c.pack ~board:c.board ~who (Printf.sprintf "moved %s to %s" (quoted c.title) to_)

(* what an edit changed, in words — the assignee and the date matter most, so they come first *)
let changes (b : Card.t) (a : Card.t) =
  List.filter_map Fun.id
    [ (if a.assignee <> b.assignee then
         Some
           (if a.assignee = "" then "unassigned " ^ quoted a.title
            else Printf.sprintf "gave %s to %s" (quoted a.title) (Access.handle_of a.assignee))
       else None);
      (if a.due <> b.due then
         Some (if a.due = "" then "cleared the date on " ^ quoted a.title else Printf.sprintf "set %s due %s" (quoted a.title) a.due)
       else None);
      (if a.title <> b.title then Some (Printf.sprintf "renamed %s to %s" (quoted b.title) (quoted a.title))
       else if a.notes <> b.notes then Some ("updated the notes on " ^ quoted a.title)
       else None) ]

let%fixture card ?(assignee = "") ?(due = "") ?(notes = "") title : Card.t =
  { id = "c"; pack = "p"; board = "b"; column = "k"; title; notes; assignee; due; rank = 1.; created_at = 0. }

let%test "an edit says what changed, the date and the title in words" =
  changes (card "Dig") (card ~due:"2026-12-24" "Dig") = [ "set “Dig” due 2026-12-24" ]
  && changes (card ~due:"2026-12-24" "Dig") (card "Dig") = [ "cleared the date on “Dig”" ]
  && changes (card "Dig") (card "Dig the vent") = [ "renamed “Dig” to “Dig the vent”" ]
  && changes (card "Dig") (card ~notes:"deep" "Dig") = [ "updated the notes on “Dig”" ]
  && changes (card "Dig") (card "Dig") = []

let[@after Cards.edit_card] edited (((before : Card.t), (after : Card.t), (who : string))) =
  List.iter (note ~pack:after.pack ~board:after.board ~who) (changes before after)

let[@after Cards.remove_card] removed (((c : Card.t), (who : string))) =
  note ~pack:c.pack ~board:c.board ~who ("removed " ^ quoted c.title)

(* pack-wide news (board = "") — the digest shows it, the board feeds don't *)
let[@after Team.accept] joined (((p : Pack.t), (m : Mate.t))) =
  note ~pack:p.id ~board:"" ~who:m.handle ("joined as " ^ String.lowercase_ascii (Mate.role_label m.role))
