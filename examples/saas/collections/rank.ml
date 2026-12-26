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

let%test "a card stands between its neighbours, and a step away from one alone" =
  between None None = step && between (Some 2048.) None = 3072. && between None (Some 1024.) = 0. && between (Some 1024.) (Some 2048.) = 1536.

(* too close to split again — time to re-space the column *)
let needs_respace (before : float option) (after : float option) =
  match before, after with Some b, Some a -> a -. b < 1e-6 | _ -> false

let%test "a gap that is halved again and again asks for more room long before a float gives out" =
  let rec halved high n = if needs_respace (Some 1024.) (Some high) then n else halved (between (Some 1024.) (Some high)) (n + 1) in
  let times = halved 2048. 0 in
  times > 20 && times < 52

(* evenly re-spaced ranks for [n] items in their current order *)
let respaced n = List.init n (fun i -> float_of_int (i + 1) *. step)

let%test "ranks with room between them" = respaced 3 = [ 1024.; 2048.; 3072. ]

(* where a card goes in a column whose OTHER cards (the moved one excluded) have [ranks], sorted:
   [before_rank = None] = at the end, [Some r] = just above the card ranked [r] *)
let slot (ranks : float list) (before_rank : float option) : float option * float option =
  match before_rank with
  | None -> ((match List.rev ranks with last :: _ -> Some last | [] -> None), None)
  | Some r ->
    let above = List.filter (fun x -> x < r) ranks in
    ((match List.rev above with x :: _ -> Some x | [] -> None), Some r)

let%test "a slot is the end of the column, or the place above a card" =
  let ranks = [ 1.; 2.; 3. ] in
  slot ranks None = (Some 3., None) && slot ranks (Some 2.) = (Some 1., Some 2.) && slot ranks (Some 1.) = (None, Some 1.)
