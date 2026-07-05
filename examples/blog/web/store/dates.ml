(* Date formatting for a "YYYY-MM-DD HH:MM:SS" UTC stamp — client-shared (a byline renders on both sides).
   Pure string work; no Unix (which is absent in the browser). *)

let months =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October";
     "November"; "December" |]

let field s a len = try int_of_string (String.sub s a len) with _ -> 0

(* "2026-03-14 07:20:00" → "March 14, 2026"; "" or malformed → "" *)
let human (stamp : string) : string =
  if String.length stamp < 10 then ""
  else
    let y = field stamp 0 4 and m = field stamp 5 2 and d = field stamp 8 2 in
    if m >= 1 && m <= 12 && y > 0 then Printf.sprintf "%s %d, %d" months.(m - 1) d y else ""

(* the machine-readable date attribute (the date portion), for <time datetime="…"> *)
let iso (stamp : string) : string = if String.length stamp >= 10 then String.sub stamp 0 10 else ""

(* RFC-822 date for RSS, e.g. "Sat, 14 Mar 2026 07:20:00 GMT" — the stamp is already UTC. Day-of-week is
   computed with Zeller's congruence (pure; no Unix, so it works client-side too). *)
let day_abbr = [| "Sat"; "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri" |]
let mon_abbr = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let rfc822 (stamp : string) : string =
  if String.length stamp < 19 then ""
  else
    let y = field stamp 0 4 and m = field stamp 5 2 and d = field stamp 8 2 in
    let hh = String.sub stamp 11 2 and mm = String.sub stamp 14 2 and ss = String.sub stamp 17 2 in
    if m < 1 || m > 12 || y = 0 then ""
    else
      let m' = if m < 3 then m + 12 else m and y' = if m < 3 then y - 1 else y in
      let k = y' mod 100 and j = y' / 100 in
      let h = (d + (13 * (m' + 1)) / 5 + k + (k / 4) + (j / 4) + (5 * j)) mod 7 in
      Printf.sprintf "%s, %02d %s %d %s:%s:%s GMT" day_abbr.(h) d mon_abbr.(m - 1) y hh mm ss
