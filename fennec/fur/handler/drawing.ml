(* Since each page has a context of its own, so has each drawing: another one at the same time knows nothing of it. *)

type by = The_server | Both_sides

let current : by option Fur.Per_render.key = Fur.Per_render.key ()
let now () = Option.join (Fur.Per_render.get current)

let with_ by f =
  let before = now () in
  Fur.Per_render.set current by;
  match f () with
  | value -> Fur.Per_render.set current before; value
  | exception e ->
    let trace = Printexc.get_raw_backtrace () in
    Fur.Per_render.set current before;
    Printexc.raise_with_backtrace e trace

let during by draw = with_ (Some by) draw
let aside f = if now () = None then f () else with_ None f

let no_change what =
  if now () <> None then
    invalid_arg
      (what ^ " while a page is drawn: that would happen for each visitor and each crawler, and again whenever the page is drawn. Do it in `load`, `submit`, an action or a method")

let%test "what is drawn is known while it is drawn, not in what is done on the way, and not after it, also when it fails" =
  Fur.Data.with_context @@ fun () ->
  let seen = ref [] in
  let look () = seen := now () :: !seen in
  look ();
  during The_server (fun () ->
      look ();
      (try during Both_sides (fun () -> look (); aside look; look (); failwith "no") with Failure _ -> look ()));
  look ();
  List.rev !seen = [ None; Some The_server; Some Both_sides; None; Some Both_sides; Some The_server; None ]

let%test "nothing is changed while a page is drawn, whoever draws it" =
  Fur.Data.with_context @@ fun () ->
  let no by = match during by (fun () -> no_change "Order.create") with () -> "" | exception Invalid_argument why -> why in
  no_change "Order.create";
  Hunt_unit.contains (no The_server) "Order.create while a page is drawn" && no Both_sides = no The_server
