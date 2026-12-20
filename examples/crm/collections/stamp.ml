(* Times as the book shows them — plain arithmetic in UTC, so the server's first paint and the browser's
   live update print the same thing without a clock library. *)

let months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

(* days since the epoch → (year, month 1-12, day) — the civil-from-days algorithm *)
let civil (t : float) =
  let z = int_of_float (Float.floor (t /. 86_400.)) + 719_468 in
  let era = (if z >= 0 then z else z - 146_096) / 146_097 in
  let doe = z - (era * 146_097) in
  let yoe = (doe - (doe / 1460) + (doe / 36_524) - (doe / 146_096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((yoe + (era * 400) + if m <= 2 then 1 else 0), m, d)

(* "Dec 20, 14:05" *)
let short (t : float) =
  let _, m, d = civil t in
  let secs = int_of_float (Float.rem t 86_400.) in
  let secs = if secs < 0 then secs + 86_400 else secs in
  Printf.sprintf "%s %d, %02d:%02d" months.(m - 1) d (secs / 3600) (secs / 60 mod 60)

(* "2026-12-20" *)
let day (t : float) = let y, m, d = civil t in Printf.sprintf "%04d-%02d-%02d" y m d

(* "today", "yesterday", "5 days ago" — whole days, for "how long has this been quiet" *)
let ago ~now t =
  match int_of_float ((now -. t) /. 86_400.) with 0 -> "today" | 1 -> "yesterday" | n -> Printf.sprintf "%d days ago" n

(* the weekday of a timestamp, 0 = Monday *)
let weekday (t : float) = (int_of_float (Float.floor (t /. 86_400.)) + 3) mod 7
