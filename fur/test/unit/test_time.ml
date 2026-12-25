open Fur.Time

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
