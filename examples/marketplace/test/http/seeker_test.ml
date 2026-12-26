(* The seeker's own corner: signing in returns them to where they were headed (never off-site), saved
   searches are kept once each and forgettable, and the board greets them by face. *)
open Hunt.Http

let%http "sign-in returns to where you were headed — never off-site" =
 fun () ->
  check "next= is honored after sign-in" (fun () ->
      get "/applications" ~expect:[ status_3xx; header_is "location" "/login?next=%2Fapplications" ];
      get "/login?next=%2Fapplications" ~expect:[ status 200; body_contains {|value="/applications" name="next"|} ];
      Board.sign_in ~next:"/applications" "rumi";
      if header "location" <> "/applications" then failwith ("went to " ^ header "location"));
  check "an off-site next is ignored" (fun () ->
      Board.sign_in ~next:"//evil.example/x" "rumi";
      if header "location" <> "/" then failwith ("went to " ^ header "location"));
  check "a wrong password keeps the way back" (fun () ->
      submit "/login?next=%2Fsearches" ~action:"/login" [ ("login", "rumi"); ("password", "nope"); ("next", "/searches") ]
        ~expect:[ status_3xx; header_is "location" "/login?error=1&next=%2Fsearches" ];
      get "/login?error=1&next=%2Fsearches" ~expect:[ status 200; body_contains "didn't match" ])

let%http "saved searches: kept once, labelled, forgettable" =
 fun () ->
  check "save from the results, twice: one search, in words" (fun () ->
      Board.sign_in "rumi";
      get "/search?region=oasis" ~expect:[ status 200; body_contains "Email me new matches" ];
      submit "/search?region=oasis" ~action:"/_do/save_search/save" [] ~expect:[ status 303 ];
      submit "/search?region=oasis" ~action:"/_do/save_search/save" [] ~expect:[ status 303 ];
      get "/searches" ~expect:[ status 200; body_contains "Oasis towns"; body_contains {|data-searches="1"|} ]);
  check "an empty search is not saved" (fun () ->
      Board.sign_in "rumi";
      submit "/search" ~action:"/_do/save_search/save?query=" [] ~expect:[ status 303; header_is "location" "/search" ]);
  check "forget it" (fun () ->
      Board.sign_in "rumi";
      submit "/searches" ~action:"/searches" [] ~expect:[ status 303; header_is "location" "/searches" ];
      get "/searches" ~expect:[ status 200; body_contains {|data-searches="0"|} ])

let%http "nobody floods the queue" =
 fun () ->
  check "five reports at once, and then in a minute" (fun () ->
      let page = "/job/" ^ Board.oasis_den () in
      let report ?expect () = submit page ~action:"?do=report" [ ("reason", "scam"); ("detail", ""); ("website", "bot") ] ?expect in
      for _ = 1 to 5 do report () done;
      report () ~expect:[ status 303; header_is "location" page ];
      get page ~expect:[ body_contains "Slow down" ])
