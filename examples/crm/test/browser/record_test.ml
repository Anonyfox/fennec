(* One den's record, live: a note written in one browser appears in another's timeline with no reload; a
   den typed in on the server form lands in the live record with its flash (Fur.flash), gone on the next
   navigation; a viewer sees the record and no way to change it. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)

let thorns page =
  page |> goto "/dens?owner=all&q=thorns" |> wait_visible "table[data-table]" |> click "td a[href^='/dens/']" |> wait_visible "article.record"

let%browser "a note in one browser lands in the other's timeline" = fun mara ->
  let rumi = another ~name:"rumi" mara in
  let mara = mara |> Bb.sign_in "mara" |> thorns and rumi = rumi |> Bb.sign_in "rumi" |> thorns in
  rumi
  |> fill "[data-note]" "Called **Iska** — decision in spring"
  |> click "[data-add-note]"
  |> expect_text "[data-entry=note]" "decision in spring"
  |> ignore;
  mara |> expect_text "[data-entry=note] strong" "Iska" |> ignore

let%browser "a den typed in lands in its live record with the flash — once" = fun page ->
  page
  |> Bb.sign_in "kit" ~at:"/new"
  |> fill "input[name=name]" "Lantern Hollow"
  |> fill "select[name=region]" "Oasis Belt"
  |> fill "input[name=tags]" "lamps, oil"
  |> click "form[data-den-form] button[type=submit]"
  |> expect_url "/dens/"
  |> expect_text "[data-flash]" "Lantern Hollow is in the book"
  |> E2e.hydrated
  |> expect_text "[data-entry=created]" "added the den"
  |> click "a[href='/deals']"
  |> expect_url "/deals"
  |> expect_detached "[data-flash]"
  |> ignore

let%browser "a viewer reads the record and has nothing to change it with" = fun page ->
  page
  |> Bb.sign_in "ash"
  |> thorns
  |> expect_present "[data-timeline]"
  |> expect_detached "[data-note]"
  |> expect_detached "[data-add-deal]"
  |> expect_detached "a.edit"
  |> ignore
