(* Server-only query helpers for the public press pages. EVERY public read funnels through [published],
   which drops drafts and orders newest-first — the SINGLE chokepoint that makes "drafts never leak" true
   by construction (an http test pins a known draft slug 404ing publicly). At blog scale a real app would
   push the [draft = false] filter + sort into an indexed [Pulse.find]; over a dozen seed articles a read-
   all + filter is the honest, simplest correct thing.

   This is a plain .ml (NOT .mlx), so it is not copied into the press client mirror — it is server-only. A
   page names [Queries] only INSIDE a [Data.Server_only.fn] fetcher, whose body the fur ppx strips from the
   browser bundle, so [Pulse]/[Queries] never reach the client. *)

module Pulse = Fennec_pulse_app

let by_date_desc (a : Article.t) (b : Article.t) = compare b.published_at a.published_at

let published () : Article.t list =
  Pulse.all Article.collection
  |> List.filter (fun (a : Article.t) -> not a.draft)
  |> List.sort by_date_desc

(* page [n] (1-based): the [size] items for that page PLUS one probe, so a caller knows a next page exists
   without a second count query (it got size+1) *)
let page_slice ~(n : int) ~(size : int) : Article.t list =
  let n = max 1 n in
  published () |> List.to_seq |> Seq.drop ((n - 1) * size) |> Seq.take (size + 1) |> List.of_seq

let by_slug (slug : string) : Article.t option =
  List.find_opt (fun (a : Article.t) -> a.slug = slug) (published ())

let by_tag (tag : string) : Article.t list =
  List.filter (fun (a : Article.t) -> List.mem tag a.tags) (published ())

let by_author (handle : string) : Article.t list =
  List.filter (fun (a : Article.t) -> a.author = handle) (published ())
