(* Server-only: the caller of a method, and the one place a workflow's bad input becomes a method error the
   board can show. (A pack you don't belong to, and a move you may not make, already answer themselves:
   the workflows say Fennec.not_found / Fennec.forbidden.) *)

let run (f : string -> 'a) : 'a = try f (Pulse.signed_in ()) with Boards.Limit why | Boards.Invalid why | Cards.Invalid why -> Pulse.forbidden ~reason:why ()
