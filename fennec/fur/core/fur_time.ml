(* Times as pages show them: pure arithmetic in UTC with no Unix and no clock library, so the server's
   first paint and the browser's live update print the same text. Everything goes through whole days
   (Float.floor (t / 86400)), never int_of_float of the raw seconds, so it is exact in the browser's
   32-bit ints too. *)

let minutes n = float_of_int n *. 60.
let hours n = float_of_int n *. 3600.
let days n = float_of_int n *. 86_400.

(* the day number since 1970-01-01, and the seconds into that day *)
let split t =
  let d = Float.floor (t /. 86_400.) in
  (int_of_float d, int_of_float (Float.floor (t -. (d *. 86_400.))))

(* days since the epoch ↔ (year, month 1-12, day): Howard Hinnant's civil-from-days and back *)
let civil_of_days z =
  let z = z + 719_468 in
  let era = (if z >= 0 then z else z - 146_096) / 146_097 in
  let doe = z - (era * 146_097) in
  let yoe = (doe - (doe / 1460) + (doe / 36_524) - (doe / 146_096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((yoe + (era * 400) + if m <= 2 then 1 else 0), m, d)

let days_of_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = ((153 * (if m > 2 then m - 3 else m + 9)) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146_097) + doe - 719_468

let civil t = civil_of_days (fst (split t))
let weekday t = (fst (split t) + 3) mod 7 |> fun w -> if w < 0 then w + 7 else w

let month_names =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October";
     "November"; "December" |]

let abbr s = String.sub s 0 3
let weekday_names = [| "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday"; "Sunday" |]
let leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0
let days_in_month y m = match m with 2 -> if leap y then 29 else 28 | 4 | 6 | 9 | 11 -> 30 | _ -> 31

let date t = let y, m, d = civil t in Printf.sprintf "%04d-%02d-%02d" y m d
let clock t = let s = snd (split t) in Printf.sprintf "%02d:%02d" (s / 3600) (s / 60 mod 60)
let datetime t = date t ^ " " ^ clock t
let short t = let _, m, d = civil t in Printf.sprintf "%s %d, %s" (abbr month_names.(m - 1)) d (clock t)
let long t = let y, m, d = civil t in Printf.sprintf "%s %d, %d" month_names.(m - 1) d y

let iso t =
  let s = snd (split t) in
  Printf.sprintf "%sT%02d:%02d:%02dZ" (date t) (s / 3600) (s / 60 mod 60) (s mod 60)

let rfc822 t =
  let y, m, d = civil t and s = snd (split t) in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" (abbr weekday_names.(weekday t)) d (abbr month_names.(m - 1)) y
    (s / 3600) (s / 60 mod 60) (s mod 60)

let ago ~now t =
  match fst (split now) - fst (split t) with
  | n when n <= 0 -> "today"
  | 1 -> "yesterday"
  | n -> Printf.sprintf "%d days ago" n

(* "2026-12-20", "2026-12-20 14:05", "2026-12-20T14:05:09Z" … → the instant, or None for anything that
   is not a real calendar day and time *)
let parse s =
  let n = String.length s in
  let num a len = if a + len > n then None else int_of_string_opt (String.sub s a len) in
  let digits a len = a + len <= n && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s a len) in
  let at i c = i < n && s.[i] = c in
  if not (n >= 10 && digits 0 4 && at 4 '-' && digits 5 2 && at 7 '-' && digits 8 2) then None
  else
    match (num 0 4, num 5 2, num 8 2) with
    | Some y, Some m, Some d when m >= 1 && m <= 12 && d >= 1 && d <= days_in_month y m -> (
      let day = float_of_int (days_of_civil y m d) *. 86_400. in
      let rest = String.sub s 10 (n - 10) in
      let rest = if rest <> "" && rest.[String.length rest - 1] = 'Z' then String.sub rest 0 (String.length rest - 1) else rest in
      match rest with
      | "" -> Some day
      | _ when String.length rest >= 6 && (rest.[0] = ' ' || rest.[0] = 'T') && rest.[3] = ':' -> (
        let field a = if digits (10 + a) 2 then num (10 + a) 2 else None in
        let sec = if String.length rest = 6 then Some 0 else if String.length rest = 9 && rest.[6] = ':' then field 7 else None in
        match (field 1, field 4, sec) with
        | Some hh, Some mm, Some ss when hh < 24 && mm < 60 && ss < 60 -> Some (day +. float_of_int ((hh * 3600) + (mm * 60) + ss))
        | _ -> None)
      | _ -> None)
    | _ -> None

let t0 = 1_797_775_509. (* 2026-12-20 14:05:09 UTC, a Sunday *)

let%test "the calendar of an instant: date, clock, short, long, ISO, RFC 822" =
  date t0 = "2026-12-20" && clock t0 = "14:05" && datetime t0 = "2026-12-20 14:05" && short t0 = "Dec 20, 14:05"
  && long t0 = "December 20, 2026" && iso t0 = "2026-12-20T14:05:09Z" && rfc822 t0 = "Sun, 20 Dec 2026 14:05:09 GMT"
  && weekday t0 = 6 && date 0. = "1970-01-01" && rfc822 0. = "Thu, 01 Jan 1970 00:00:00 GMT"

let%test "leap days and the far side of the epoch round-trip" =
  date (Option.get (parse "2024-02-29")) = "2024-02-29" && parse "2026-02-29" = None
  && date (-1.) = "1969-12-31" && clock (-1.) = "23:59" && date (Option.get (parse "1900-03-01")) = "1900-03-01"

let%test "parse reads a day, a minute or a second, with a space or T, and refuses the rest" =
  parse "2026-12-20 14:05:09" = Some t0 && parse "2026-12-20T14:05:09Z" = Some t0
  && parse "2026-12-20 14:05" = Some (t0 -. 9.) && parse "2026-12-20" = Some (t0 -. 50_709.)
  && List.for_all (fun s -> parse s = None) [ ""; "2026-13-01"; "2026-12-32"; "2026-12-20 24:00"; "26-12-20"; "2026-12-20x"; "2026-1-2" ]

let%test "ago counts calendar days, never a negative" =
  ago ~now:t0 t0 = "today" && ago ~now:t0 (t0 -. days 1) = "yesterday" && ago ~now:t0 (t0 -. days 5) = "5 days ago"
  && ago ~now:t0 (t0 +. hours 3) = "today" && days 2 = 172_800. && hours 1 = minutes 60
