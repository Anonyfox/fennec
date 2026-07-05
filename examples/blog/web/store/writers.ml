(* The Burrow Post's writers — a small, FIXED registry, so it is code-declared config (not user data in
   the DB). Client-shared (part of paper_store): both the server AND the browser resolve an article's
   [author] handle to a display name + bio with no round-trip. Articles reference an author by handle;
   an unknown handle just falls back to the handle itself. *)

type t = { handle : string; name : string; bio : string }

let all : t list =
  [ { handle = "vera"; name = "Vera Swift";
      bio = "Field correspondent. Files dispatches from the far dunes, usually at dawn, usually hungry." };
    { handle = "dig"; name = "Dig Barrow";
      bio = "Engineering desk. Writes about how burrows are dug, shored, and — occasionally — flooded." };
    { handle = "sable"; name = "Sable Fenn";
      bio = "Interviews & long reads. Has never once let a subject leave without a second cup of tea." } ]

let find (handle : string) : t option = List.find_opt (fun a -> a.handle = handle) all
let name (handle : string) : string = match find handle with Some a -> a.name | None -> handle
let bio (handle : string) : string = match find handle with Some a -> a.bio | None -> ""
(* js-shipping lib (paper_store): no inline tests — resolution is covered by the http suite (L5). *)
