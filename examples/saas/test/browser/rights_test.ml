(* Rights count at once, also for a board that is open: the alpha makes a scout a builder, and their board gets its handles; the alpha removes them, and
   the pack does not exist for them any more. Nobody reloads anything. In a file of its own, for the pack is another one afterwards. *)
open Hunt.Browser
module E2e = Fennec_e2e.Make (Hunt)

let sign_in who page =
  page
  |> goto ~endpoint:"app" "/login"
  |> fill "input[name=login]" who
  |> fill "input[name=password]" "open-sesame"
  |> click "form[data-login] button[type=submit]"
  |> expect_url "/p/"
  |> E2e.hydrated

let%browser "another role, or none, is there on an open board without a reload" = fun kit ->
  let sable = another ~name:"sable" kit |> sign_in "sable" |> click "a[href$='/members']" |> expect_url "/members" in
  let kit = kit |> sign_in "kit" |> click "[data-board-link]" |> expect_url "/b/" |> wait_visible "section.lane" |> expect_count ".compose" 0 in
  sable |> fill "[data-mate=kit] select[name=role]" "builder" |> click "[data-mate=kit] .row-actions button" |> expect_url "/members" |> ignore;
  kit |> wait_visible ".compose" |> ignore;
  sable |> click "[data-mate=kit] td:last-child button" |> expect_count "[data-mate=kit]" 0 |> ignore;
  kit |> expect_count "section.lane" 0 |> expect_text "h1" "Not found" |> ignore
