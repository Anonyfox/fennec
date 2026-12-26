(* What is decided when an article is saved: when it was published, its address, and the name under it. *)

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

(* of two articles with one title, the second is my-title-2 *)
let free_slug title =
  let base = slugify title in
  let rec free n =
    let slug = if n = 1 then base else Printf.sprintf "%s-%d" base n in
    if Article.find_one Article.([%q slug = slug]) = None then slug else free (n + 1)
  in
  free 1

(* the date of an article that is saved: that of when it first went live, and none for a draft *)
let published_at ~draft (existing : Article.t option) =
  match existing with
  | _ when draft -> ""
  | Some a when a.published_at <> "" -> a.published_at
  | _ -> now_stamp ()

(* the name under an article *)
let byline me =
  match Fennec.Accounts.find_user (Fennec.Accounts.current ()) (By_id me) with
  | Ok (Some { username = Some name; _ }) -> name
  | _ -> "The Burrow Post"
