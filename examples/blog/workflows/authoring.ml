(* What is decided when an article is saved: when it was published, and its address. *)

(* "YYYY-MM-DD HH:MM:SS" in UTC: of a fixed width, so it sorts as a text *)
let now_stamp () : string =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

(* SLUG-FOREVER: derive a url-safe slug from the title once, on first save; an edit keeps its existing slug.
   Lowercases, keeps [a-z0-9], collapses every other run into a single "-"; an empty result is "untitled". *)
let slugify (title : string) : string =
  let parts = ref [] and cur = Buffer.create 16 in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char cur c
      else if Buffer.length cur > 0 then (parts := Buffer.contents cur :: !parts; Buffer.clear cur))
    title;
  if Buffer.length cur > 0 then parts := Buffer.contents cur :: !parts;
  match String.concat "-" (List.rev !parts) with "" -> "untitled" | s -> s
