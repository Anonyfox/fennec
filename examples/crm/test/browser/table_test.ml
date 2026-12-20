(* The dens table for the people who live in it: the keyboard (Fur.on_key — j k walk, x picks, Enter
   opens, Escape lets go, / searches), and the manager's bulk handover — picked rows, the page, or every
   den the VIEW matches, handed over in one move and updated live in the table. *)
open Fennec_hunt.Live

let%browser "the keyboard walks, picks and opens rows" = fun page ->
  page
  |> Bb.sign_in "mara" ~at:"/dens?owner=all"
  |> wait_visible "table[data-table]"
  |> press "body" "j" |> press "body" "j" |> press "body" "j"
  |> expect_count "tr.cursor" 1
  |> press "body" "x"
  |> expect_count "tr.picked" 1
  |> expect_text "[data-bulk-scope=picked]" "1 den"
  |> press "body" "j" |> press "body" "x"
  |> expect_text "[data-bulk-scope=picked]" "2 dens"
  |> press "body" "Escape"
  |> expect_detached "[data-bulk]"
  (* / lands in the search box — and typing there is typing, not shortcuts *)
  |> press "body" "/"
  |> expect_js ~descr:"the search box has focus" "document.activeElement.matches('[data-search]')"
  |> press "[data-search]" "j"
  |> expect_count "tr.picked" 0
  |> eval "document.activeElement.blur()"
  (* Enter opens the row under the cursor *)
  |> press "body" "Enter"
  |> expect_url "/dens/"
  |> wait_visible "article.record"
  |> ignore

let%browser "a view is its URL: sorting by a heading, searching on Enter" = fun page ->
  page
  |> Bb.sign_in "mara" ~at:"/dens?owner=all"
  |> click "a[data-sort=size]"
  |> expect_url "sort=size"
  |> click "a[data-sort=size]"
  |> expect_url "sort=-size"
  |> type_enter "[data-search]" "thorns"
  |> expect_url "q=thorns"
  |> expect_attr "table[data-table]" "data-total" "1"
  |> expect_text "table[data-table]" "Den of Thorns"
  |> ignore

(* the whole book is 36 dens over two pages: picking the page offers the rest of the view *)
let%browser "every den the view matches, handed over at once — and the table follows live" = fun page ->
  page
  |> Bb.sign_in "mara" ~at:"/dens?owner=all&sort=name"
  |> expect_attr "table[data-table]" "data-total" "36"
  |> click "[data-pick-page]"
  |> expect_text "[data-bulk-scope=page]" "All 25 on this page"
  |> click "[data-select-all]"
  |> expect_text "[data-bulk-scope=all]" "All 36 dens"
  |> fill "[data-reassign-to]" "rumi"
  |> click "[data-reassign]"
  (* the count is what MOVED: rumi already held 14 of the 36 *)
  |> expect_text "[data-bulk-done]" "Handed 22 dens over."
  (* the table re-renders from the publication: every row on the page now says rumi — the second page too *)
  |> expect_js ~descr:"every row on page 1 is rumi's"
       "[...document.querySelectorAll('table[data-table] tbody tr')].every(r => r.textContent.includes('rumi'))"
  |> click "a[data-page=next]"
  |> expect_text "[data-pager]" "Page 2 of 2"
  |> expect_js ~descr:"every row on page 2 is rumi's"
       "[...document.querySelectorAll('table[data-table] tbody tr')].every(r => r.textContent.includes('rumi'))"
  |> ignore
