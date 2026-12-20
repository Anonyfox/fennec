(* Server-only: the caller of a method, and the one place the workflows' refusals become method errors the
   page can show. A den someone can't see is "Not found" — the same as one that doesn't exist. *)

let run (f : string -> 'a) : 'a =
  match Pulse.user_id () with
  | None -> Pulse.forbidden ~reason:"Sign in first" ()
  | Some uid -> (
    try f uid with
    | Access.Hidden -> Pulse.forbidden ~reason:"Not found" ()
    | Access.Denied why | Book.Invalid (_, why) -> Pulse.forbidden ~reason:why ())
