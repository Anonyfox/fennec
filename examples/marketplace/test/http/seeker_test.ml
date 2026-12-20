(* The seeker's own corner: signing in returns them to where they were headed (never off-site), saved
   searches are kept once each and forgettable, and the board greets them by face. *)
open Fennec_hunt.Http

let%http "sign-in returns to where you were headed — never off-site" =
 fun () ->
  check "next= is honored after sign-in" (fun () ->
      get "/applications" ~expect:[ status 302; header_is "location" "/login?next=%2Fapplications" ];
      get "/login?next=%2Fapplications" ~expect:[ status 200; body_contains {|value="/applications" name="next"|} ];
      Board.sign_in ~next:"/applications" "rumi";
      if header "location" <> "/applications" then failwith ("went to " ^ header "location"));
  check "an off-site next is ignored" (fun () ->
      Board.sign_in ~next:"//evil.example/x" "rumi";
      if header "location" <> "/" then failwith ("went to " ^ header "location"));
  check "a wrong password keeps the way back" (fun () ->
      Board.submit "/login?next=%2Fsearches" ~action:"/login" [ ("login", "rumi"); ("password", "nope"); ("next", "/searches") ]
        ~expect:[ status 302; header_is "location" "/login?error=1&next=%2Fsearches" ];
      get "/login?error=1&next=%2Fsearches" ~expect:[ status 200; body_contains "didn't match" ])

let%http "saved searches: kept once, labelled, forgettable" =
 fun () ->
  check "save from the results, twice: one search, in words" (fun () ->
      Board.sign_in "rumi";
      get "/search?region=oasis" ~expect:[ status 200; body_contains "Email me new matches" ];
      Board.submit "/search?region=oasis" ~action:"/searches" [ ("query", "region=oasis") ] ~expect:[ status 303 ];
      Board.submit "/search?region=oasis" ~action:"/searches" [ ("query", "region=oasis") ] ~expect:[ status 303 ];
      get "/searches" ~expect:[ status 200; body_contains "Oasis towns"; body_contains {|data-searches="1"|} ]);
  check "an empty search is not saved" (fun () ->
      Board.sign_in "rumi";
      Board.submit "/search" ~action:"/searches" [ ("query", "") ] ~expect:[ status 303; header_is "location" "/search" ]);
  check "forget it" (fun () ->
      Board.sign_in "rumi";
      get "/searches" ~expect:[ status 200 ];
      let id = List.hd (Board.all_after (response_body ()) {|action="/searches/|}) in
      Board.submit "/searches" ~action:("/searches/" ^ id) [] ~expect:[ status 303 ];
      get "/searches" ~expect:[ status 200; body_contains {|data-searches="0"|} ])
