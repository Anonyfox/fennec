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
