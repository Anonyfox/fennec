(* The whole marketplace in a real browser, both sides of it and the desk between: an employer posts a
   den, a moderator approves it on the desk, a seeker finds it by searching, applies with a CV picked in
   the file input, and the employer finds the application with the CV to download. Denhunt ships zero
   JavaScript — every step is a link or a form, what a browser does with scripts off. One browser, one
   cookie: on localhost the board and the desk share it, so each hand signs in as they take over. *)
open Fennec_hunt.Live

let sign_in ?endpoint who page =
  page
  |> goto ?endpoint "/login"
  |> fill "input[name=login]" who
  |> fill "input[name=password]" "open-sesame"
  |> click "form[action='/login'] button[type=submit]"
  |> expect_detached "form[action='/login']"

let%browser "post → approve → find → apply with a CV → the employer reads it" = fun page ->
  let page =
    page
    |> sign_in "oasis"
    |> goto "/post"
    |> fill "input[name=title]" "Lantern keeper"
    |> fill "input[name=summary]" "Keep the night lanterns lit along the east road."
    |> fill "textarea[name=description]" "Oil and wicks provided.\nDusk to dawn, four nights a week."
    |> fill "input[name=salary_min]" "31000"
    |> fill "input[name=salary_max]" "35000"
    |> click "button[value=submit]"
    |> expect_url "/listings/"
    |> expect_text ".manage-status" "In review"
  in
  let manage = read_url page in
  (* …/listings/<id>?done=… → <id> *)
  let id =
    let path = List.hd (String.split_on_char '?' manage) in
    List.nth (String.split_on_char '/' path) (List.length (String.split_on_char '/' path) - 1)
  in
  page
  |> sign_in ~endpoint:"admin" "warden"
  |> expect_text "[data-pending]" "Lantern keeper"
  |> click ("a[href='/listings/" ^ id ^ "']")
  |> click "button[value=approve]"
  |> expect_text "[data-notice=done]" "is now live"
  |> sign_in "rumi"
  |> goto "/"
  |> fill "input[name=q]" "lantern"
  |> click "form[role=search] button"
  |> expect_url "q=lantern"
  |> expect_text ".cards" "Lantern keeper"
  |> click ".cards a[href^='/job/lantern-keeper-']"
  |> expect_text "h1" "Lantern keeper"
  |> click "[data-apply] a"
  |> fill "input[name=name]" "Rumi"
  |> fill "textarea[name=note]" "I have kept lanterns since I was a kit."
  |> upload "input[name=cv]" ~filename:"rumi.pdf" ~content_type:"application/pdf" "%PDF-1.7\nRumi, lantern keeper.\n%%EOF\n"
  |> click "form[data-apply-form] button[type=submit]"
  |> expect_url "applied=1"
  |> expect_text "[data-notice=applied]" "Your application is in"
  |> expect_text "[data-apply]" "You applied on"
  |> sign_in "oasis"
  |> goto ("/listings/" ^ id)
  |> expect_attr "[data-apps]" "data-apps" "1"
  |> expect_text ".apps" "rumi.pdf"
  |> expect_text ".apps" "I have kept lanterns"
  |> expect_attr (".apps a[href^='/cv/']") "download" ""
  |> ignore
