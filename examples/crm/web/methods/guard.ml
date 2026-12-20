(* Server-only: the caller of a method, and the one place a workflow's bad input becomes a method error the
   page can show. (A den someone can't see, and a move they may not make, already answer themselves: the
   workflows say Fennec.not_found / Fennec.forbidden.) *)

let run (f : string -> 'a) : 'a = try f (Pulse.signed_in ()) with Book.Invalid (_, why) -> Pulse.forbidden ~reason:why ()
