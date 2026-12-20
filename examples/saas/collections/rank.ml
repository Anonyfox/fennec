(* Card (and column) order without renumbering: every item carries a float [rank]; a move gives the moved
   item a rank BETWEEN its new neighbours, so one move writes one document — never the whole column. The
   choice over index rebalancing is deliberate: concurrent moves by two packmates touch different
   documents and never fight over positions. Halving a gap ~50 times exhausts a double's precision, so
   when a gap gets that thin the column is re-spaced ([needs_respace] / [respaced]) — rare, and done by
   the server in the same transaction as the move.

   The same functions run in the browser (the optimistic move) and on the server (the real one), so the
   card lands where the server will put it. *)

let step = 1024.

(* the rank for an item placed between [before] (the item above, if any) and [after] (below, if any) *)
let between (before : float option) (after : float option) : float =
  match before, after with
  | None, None -> step
  | Some b, None -> b +. step
  | None, Some a -> a -. step
  | Some b, Some a -> (b +. a) /. 2.

(* too close to split again — time to re-space the column *)
let needs_respace (before : float option) (after : float option) =
  match before, after with Some b, Some a -> a -. b < 1e-6 | _ -> false

(* evenly re-spaced ranks for [n] items in their current order *)
let respaced n = List.init n (fun i -> float_of_int (i + 1) *. step)

(* where a card goes in a column whose OTHER cards (the moved one excluded) have [ranks], sorted:
   [before_rank = None] = at the end, [Some r] = just above the card ranked [r] *)
let slot (ranks : float list) (before_rank : float option) : float option * float option =
  match before_rank with
  | None -> ((match List.rev ranks with last :: _ -> Some last | [] -> None), None)
  | Some r ->
    let above = List.filter (fun x -> x < r) ranks in
    ((match List.rev above with x :: _ -> Some x | [] -> None), Some r)
