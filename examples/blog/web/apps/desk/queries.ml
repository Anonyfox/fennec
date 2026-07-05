(* Server-only queries for the desk (admin) — unlike the public press, these show DRAFTS (the desk is
   behind the login, so it sees everything). Plain .ml → not mirrored into the desk bundle; a page names
   [Queries] only inside a Server_only.fn fetcher, whose body the ppx strips from the browser. *)

module Pulse = Fennec_pulse_app

(* the article list, DRAFTS FIRST (they need attention), then newest published first *)
let all () : Article.t list =
  Pulse.all Article.collection
  |> List.sort (fun (a : Article.t) (b : Article.t) ->
         match (a.draft, b.draft) with
         | true, false -> -1
         | false, true -> 1
         | _ -> compare b.published_at a.published_at)

let by_slug (slug : string) : Article.t option =
  List.find_opt (fun (a : Article.t) -> a.slug = slug) (Pulse.all Article.collection)
