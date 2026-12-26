(* A brand-new person's first run — never a blank screen: sign up → name the pack and its first board →
   invite the crew (or skip) → the board, with its three columns, ready for the first card. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)

let%browser "sign up, found a pack, skip the invites, add the first card" = fun page ->
  page
  |> goto ~endpoint:"app" "/signup"
  |> fill "input[name=handle]" "zerda"
  |> fill "input[name=email]" "zerda@dens.example"
  |> fill "input[name=password]" "dune-test-pass"
  |> click "form[data-signup] button[type=submit]"
  |> expect_url "/new"
  |> expect_text "h1" "Name your pack"
  |> fill "input[name=name]" "Erg Runners"
  |> fill "input[name=first_board]" "Night route"
  |> click "form[data-found] button[type=submit]"
  |> expect_url "/welcome"
  |> expect_text "h1" "Who digs with you?"
  |> click "[data-skip]"
  |> expect_url "/b/"
  |> E2e.hydrated
  |> expect_count "section.lane" 3
  |> expect_text "h1" "Night route"
  |> type_enter "section.lane[data-name='To dig'] .compose input" "Chart the first dune"
  |> expect_text "section.lane[data-name='To dig']" "Chart the first dune"
  |> expect_text "[data-feed]" "zerda added “Chart the first dune”"
  |> ignore

let%browser "an empty name is refused in words, before and after the server" = fun page ->
  page
  |> goto ~endpoint:"app" "/signup"
  |> fill "input[name=handle]" "fennel"
  |> fill "input[name=email]" "fennel@dens.example"
  |> fill "input[name=password]" "dune-test-pass"
  |> click "form[data-signup] button[type=submit]"
  |> expect_url "/new"
  (* the browser's own required check is bypassed by spaces; the server answers in the app's words *)
  |> fill "input[name=name]" "   "
  |> fill "input[name=first_board]" "Route"
  |> click "form[data-found] button[type=submit]"
  |> expect_text "form[data-found]" "Give the pack a name"
  |> ignore
