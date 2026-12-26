(* Creates an article (of an empty slug) or changes the one with this slug, and returns the slug, so that the desk can go to the post. The slug
   and the date are decided in workflows/authoring.ml. *)
let access = signed_in

let call ~(draft : Draft.t) me : string =
  let existing = if draft.slug = "" then None else Article.(find_one [%q slug = draft.slug]) in
  let published_at = Authoring.published_at ~draft:draft.draft existing in
  match existing with
  | Some (a : Article.t) ->
    (* the permanent slug, the id, the author and the picture stay *)
    ignore (Article.save { a with title = draft.title; body = draft.body; tags = draft.tags; draft = draft.draft; published_at });
    a.slug
  | None ->
    let slug = Authoring.free_slug draft.title in
    ignore
      (Article.create
         { Article.id = ""; slug; title = draft.title; body = draft.body; tags = draft.tags; author = Authoring.byline me; hero = ""; published_at;
           draft = draft.draft });
    slug
