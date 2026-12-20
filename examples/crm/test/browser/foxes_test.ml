(* The people table, live across a handover: a fox carries its den's owner, so when a manager hands kit's
   Salt Cellar to rumi in one browser, its people appear in rumi's open foxes table in the other — pushed
   by the "book.foxes" publication, no reload. *)
open Fennec_hunt.Live

let%browser "a handed-over den's people arrive in the new owner's table, live" = fun mara ->
  let rumi = another ~name:"rumi" mara in
  let rumi = rumi |> Bb.sign_in "rumi" ~at:"/foxes" |> wait_visible "table[data-table]" in
  rumi |> expect_js ~descr:"no Salt Cellar people yet" "!document.querySelector('table[data-table]').textContent.includes('Salt Cellar')" |> ignore;
  let before = rumi |> read_attr "table[data-table]" "data-total" in
  mara
  |> Bb.sign_in "mara" ~at:"/dens?owner=all&q=salt%20cellar"
  |> expect_attr "table[data-table]" "data-total" "1"
  |> click "input[data-pick]"
  |> fill "[data-reassign-to]" "rumi"
  |> click "[data-reassign]"
  |> expect_text "[data-bulk-done]" "Handed 1 den over."
  |> ignore;
  rumi
  |> expect_text "table[data-table]" "Salt Cellar"
  |> expect_js ~descr:"the count grew by the den's people"
       (Printf.sprintf "document.querySelector('table[data-table]').dataset.total * 1 > %s" (Option.value before ~default:"0"))
  |> ignore
