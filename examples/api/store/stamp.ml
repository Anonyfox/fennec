(* One fixed-width UTC stamp — "YYYY-MM-DD HH:MM:SS". Fixed width means string comparison IS
   chronological comparison, so [~sort] and range queries work on the raw field with no date type. *)

let now () : string =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (t.Unix.tm_year + 1900) (t.Unix.tm_mon + 1) t.Unix.tm_mday
    t.Unix.tm_hour t.Unix.tm_min t.Unix.tm_sec

(* ──── tests ──── *)

let%test "fixed width (19 chars), so stamps sort lexically" = String.length (now ()) = 19
let%test "shape is YYYY-MM-DD HH:MM:SS" =
  let s = now () in
  s.[4] = '-' && s.[7] = '-' && s.[10] = ' ' && s.[13] = ':' && s.[16] = ':'
