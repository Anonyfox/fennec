(* The import wizard in a browser: pick a file, see every row's verdict, confirm, undo. *)
open Fennec_hunt.Live

let sheet =
  "name,region,owner,contact,email\n\
   Copper Hollow,Red Canyon,rumi,Tamsin Vell,tamsin@copper.example\n\
   Glass Dunes,Moon Basin,kit,,\n\
   Thornwell,North Rim,rumi,Pell,pell-at-thornwell.example\n\
   ,,,,\n"

let%browser "upload → a verdict per row → confirm → undo" = fun page ->
  page
  |> Bb.sign_in "mara" ~at:"/import"
  |> upload "input[name=sheet]" ~filename:"dens.csv" ~content_type:"text/csv" sheet
  |> click "form[data-import-form] button[type=submit]"
  |> expect_url "/import/"
  |> expect_text "[data-count=ready]" "1 ready"
  |> expect_text "[data-count=refused]" "2 refused"
  |> expect_text "[data-count=blank]" "1 blank"
  |> expect_text "tr[data-line='3'] [data-verdict=refused]" "region"
  |> expect_text "tr[data-line='4'] [data-verdict=refused]" "isn't an email address"
  |> click "[data-confirm]"
  |> expect_text "[data-import-status=applied]" "Imported 1 dens"
  |> click "[data-undo]"
  |> expect_text "[data-import-status=undone]" "Undone"
  |> ignore
