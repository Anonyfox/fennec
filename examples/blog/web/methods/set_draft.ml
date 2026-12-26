(* Publishes an article with one click, or takes it back. The first time that it goes live is its date, and a draft has none. *)
let access = signed_in

let call ~(slug : string) ~(draft : bool) _me : unit =
  match Article.(find_one [%q slug = slug]) with
  | Some (a : Article.t) -> ignore (Article.save { a with draft; published_at = Authoring.published_at ~draft (Some a) })
  | None -> ()
