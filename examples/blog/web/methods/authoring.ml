(* Server-only helpers shared by the write methods (save_article / set_draft). A plain [.ml] in
   web/methods/ is NOT copied into the -data-client mirror — that mirror globs [*.mlx] only — so this stays
   server-side: [Unix] never reaches the browser bundle, and the helpers live in ONE place instead of
   inlined per method. (The methods reference [Authoring.*] from their ~server bodies, which the client
   build strips anyway.) *)

(* the publish stamp: "YYYY-MM-DD HH:MM:SS" UTC, fixed-width so it sorts lexically (Dates formats it) *)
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
