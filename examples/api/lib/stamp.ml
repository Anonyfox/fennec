(* The time in UTC, always as long, so that what comes later is also greater as text. *)

let now () : string =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (t.Unix.tm_year + 1900) (t.Unix.tm_mon + 1) t.Unix.tm_mday
    t.Unix.tm_hour t.Unix.tm_min t.Unix.tm_sec

let%test "all are of one length" = String.length (now ()) = 19
let%test "shape is YYYY-MM-DD HH:MM:SS" =
  let s = now () in
  s.[4] = '-' && s.[7] = '-' && s.[10] = ' ' && s.[13] = ':' && s.[16] = ':'
