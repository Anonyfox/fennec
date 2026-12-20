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

let leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0
let days_in_month y m = match m with 2 -> if leap y then 29 else 28 | 4 | 6 | 9 | 11 -> 30 | _ -> 31

(* a real calendar day: "2026-12-21" (and not "2026-02-30") *)
let valid_due d =
  d = ""
  || String.length d = 10
     && d.[4] = '-' && d.[7] = '-'
     && String.for_all (fun c -> c = '-' || (c >= '0' && c <= '9')) d
     && (match int_of_string_opt (String.sub d 0 4), int_of_string_opt (String.sub d 5 2), int_of_string_opt (String.sub d 8 2) with
        | Some y, Some m, Some day -> m >= 1 && m <= 12 && day >= 1 && day <= days_in_month y m
        | _ -> false)

(* the UTC calendar day of a timestamp, "YYYY-MM-DD" — plain arithmetic (days → civil date), so the
   browser and the server agree on "today" without a clock library *)
let day_of (t : float) =
  let z = int_of_float (Float.floor (t /. 86_400.)) + 719_468 in
  let era = (if z >= 0 then z else z - 146_096) / 146_097 in
  let doe = z - (era * 146_097) in
  let yoe = (doe - (doe / 1460) + (doe / 36_524) - (doe / 146_096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) + if m <= 2 then 1 else 0 in
  Printf.sprintf "%04d-%02d-%02d" y m d

(* how a due day reads next to [today]: overdue, today, or upcoming *)
type urgency = No_date | Overdue | Today | Upcoming

let urgency ~today due = if due = "" then No_date else if due < today then Overdue else if due = today then Today else Upcoming
