(* Removes an article by its permanent slug. It is gone from every open desk and every page of the magazine. Whoever has a desk
   edits all of it. *)
let access ~slug:_ = signed_in ()
let call ~(slug : string) _me : unit = Option.iter Article.delete Article.(find_one [%q slug = slug])
