(* The storefront in a real browser. The shop ships ZERO JavaScript, so there is nothing to hydrate: every
   step is a link or a form POST, exactly what a buyer's browser does with scripts off. This is the whole
   purchase, end to end — the pack badge counts up, the checkout places the order, the badge returns to
   zero, and the last stove is gone from the shelf. *)
open Fennec_hunt.Live

let%browser "a buyer adds the last stove, checks out, and it's sold out after" = fun page ->
  page
  |> goto "/gear/ember-stove"
  |> expect_text ".nav-count" "0"
  |> click ".atp button"
  |> expect_url "added=1"
  |> expect_text ".nav-count" "1"
  |> expect_text ".notice" "In your pack"
  |> goto "/cart"
  |> expect_text "[data-total]" "$138.00"
  |> click "a[href='/checkout']"
  |> fill "input[name=email]" "rumi@dunes.example"
  |> fill "input[name=name]" "Rumi Fennec"
  |> fill "input[name=address]" "3 Burrow Lane"
  |> fill "input[name=postcode]" "84100"
  |> fill "input[name=city]" "Dune Town"
  |> fill "input[name=country]" "Sahara"
  |> click "main form button[type=submit]"
  |> expect_url "/orders/"
  |> expect_text "h1" "set aside for you"
  |> expect_text ".nav-count" "0"
  |> goto "/gear/ember-stove"
  |> expect_text ".atp" "Sold out"
  |> ignore
