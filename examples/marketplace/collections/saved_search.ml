(* A saved search — literally a bookmark of a /search URL, kept server-side so the daily digest can run it
   again. [query] is the canonical query string (Finder.to_query), [last_sent] when its matches were last
   mailed (0 = never): the digest only ever mails what was published after that. *)

type t = {
  id : string;
  user : string;
  email : string; [@trim] [@email]
  query : string; [@max_len 400]
  label : string; [@trim] [@max_len 120]
  created_at : float;
  last_sent : float;
}
[@@deriving collection ~name:"saved_searches"]

let () = [%index user]
