(* An article's [published_at] is a fixed-width "YYYY-MM-DD HH:MM:SS" UTC stamp ("" while a draft), so
   the press sorts on the raw string. Showing it reads the instant with Fur.Time, the same on both sides. *)

let shown f (stamp : string) = match Fur.Time.parse stamp with Some t -> f t | None -> ""

(* "March 14, 2026" *)
let human = shown Fur.Time.long

(* "2026-03-14", for <time datetime="…"> *)
let iso = shown Fur.Time.date

(* "Sat, 14 Mar 2026 07:20:00 GMT", for RSS *)
let rfc822 = shown Fur.Time.rfc822

let%test "a stamp reads as a day, a date attribute and an RSS date; a draft's empty stamp as nothing" =
  human "2026-03-14 07:20:00" = "March 14, 2026" && iso "2026-03-14 07:20:00" = "2026-03-14"
  && rfc822 "2026-03-14 07:20:00" = "Sat, 14 Mar 2026 07:20:00 GMT" && human "" = ""
