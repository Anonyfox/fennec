(* Server-only: the caller of a method, and the one place the workflows' refusals become method errors
   the board can show. A pack you don't belong to is "Not found" — the same as one that doesn't exist. *)

let run (f : string -> 'a) : 'a =
  match Pulse.user_id () with
  | None -> Pulse.forbidden ~reason:"Sign in first" ()
  | Some uid -> (
    try f uid with
    | Scoped.Hidden -> Pulse.forbidden ~reason:"Not found" ()
    | Scoped.Denied why | Boards.Limit why | Boards.Invalid why | Cards.Invalid why -> Pulse.forbidden ~reason:why ())
