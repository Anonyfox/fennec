(* What the review page posts: confirm the import, or (once confirmed) undo it. *)
type t = { action : string [@one_of ([ "confirm"; "undo" ], "Confirm or undo")] } [@@deriving model]
