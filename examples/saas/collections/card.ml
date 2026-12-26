(* A card. It lives in one column and is ordered there by [rank] (rank.ml). [assignee] is a user id ("" =
   nobody); [due] is a calendar day, "YYYY-MM-DD" ("" = no date) — a crew plans in days, not instants. *)

type t = {
  id : string;
  pack : string;
  board : string;
  column : string;
  title : string; [@trim] [@non_empty] [@max_len 140]
  notes : string; [@trim] [@max_len 4000]
  assignee : string;
  due : string;
  rank : float;
  created_at : float;
}
[@@deriving collection ~name:"cards"]

let () = [%index board; pack; column]

(* one board of a pack — (pack, board): its cards *)
let of_board = Pulse.Publication.define "board.cards" ~params:Sift.(a2 string string)

(* a due day is a real calendar day, "2026-12-21" (and not "2026-02-30"), or none — the same check on
   both sides; days compare as strings *)
let valid_due d = d = "" || (String.length d = 10 && Fur.Time.parse d <> None)

let%test "a day is one of the calendar, or none at all" =
  List.for_all valid_due [ ""; "2026-12-24"; "2028-02-29" ]
  && not (List.exists valid_due [ "24.12.2026"; "2026-13-01"; "2026-12-32"; "2027-02-29"; "2026-04-31" ])

(* how a due day reads next to [today]: overdue, today, or upcoming *)
type urgency = No_date | Overdue | Today | Upcoming

let urgency ~today due = if due = "" then No_date else if due < today then Overdue else if due = today then Today else Upcoming

let%test "how urgent a card is, seen from today" =
  List.map (urgency ~today:"2026-12-21") [ "2026-12-20"; "2026-12-21"; "2027-01-02"; "" ] = [ Overdue; Today; Upcoming; No_date ]
