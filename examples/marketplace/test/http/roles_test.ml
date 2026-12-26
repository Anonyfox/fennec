(* THE ROLE MATRIX — the marketplace's correctness is this table (server.ml's header draws it). Every
   cell, over a live server: a guest is sent to sign in (and back again after), a signed-in face without
   the permission gets 403, the right face gets the page, and an employer can never see another
   employer's den, applications or CVs (404 — their existence is nobody else's business). *)
open Hunt.Http

let protected_ = [ "/applications"; "/searches"; "/dashboard"; "/post"; "/org"; "/listings/x"; "/cv/x" ]

let%http "a guest browses, and is sent to sign in for everything else" =
 fun () ->
  check "the public side is open" (fun () ->
      let slug = Board.oasis_den () in
      List.iter (fun p -> get p ~expect:[ status 200 ]) [ "/"; "/search"; "/search?region=erg"; "/job/" ^ slug; "/orgs/oasis-works"; "/join"; "/login" ]);
  check "every private page sends a guest to sign in — and remembers where they were headed" (fun () ->
      List.iter (fun p -> get p ~expect:[ status_3xx; header_contains "location" ("/login?next=" ^ url_encode p) ]) protected_;
      get "/apply/whatever" ~expect:[ status_3xx; header_is "location" "/login?next=%2Fapply%2Fwhatever" ]);
  check "the desk sends a guest to its sign-in" (fun () ->
      get "/" ~endpoint:"admin" ~expect:[ status_3xx; header_contains "location" "/login" ]);
  check "a guest cannot POST past a guard either" (fun () ->
      post "/_do/save_search/save?query=region%3Doasis" ~form:[] ~expect:[ status 403; body_contains "CSRF" ];
      (* a real session's token still doesn't get a guest past the guard *)
      submit "/login" ~action:"/_do/save_search/save?query=region%3Doasis" [] ~expect:[ status_3xx; header_is "location" "/login?next=%2Flogin" ];
      submit "/login" ~action:"/searches?do=forget&id=x" [] ~expect:[ status_3xx; header_contains "location" "/login" ])

let%http "a seeker applies and saves searches — nothing of the employer's or the desk's" =
 fun () ->
  check "seeker cells" (fun () ->
      let slug = Board.oasis_den () in
      Board.sign_in "rumi";
      List.iter (fun p -> get p ~expect:[ status 200 ]) [ "/apply/" ^ slug; "/applications"; "/searches" ];
      List.iter (fun p -> get p ~expect:[ status 403 ]) [ "/dashboard"; "/post"; "/org"; "/listings/x"; "/cv/x" ];
      get "/" ~endpoint:"admin" ~expect:[ status 403 ];
      get "/" ~expect:[ status 200; body_contains {|data-face="seeker"|}; body_contains {|href="/applications"|} ])

let%http "an employer manages their own dens only" =
 fun () ->
  check "employer cells, and another employer's den is a 404" (fun () ->
      (* a second employer posts a den first … *)
      Board.join_employer ~email:"jobs@mirage.example" ~org:"Mirage Co";
      let theirs = Board.post_den "Mirage keeper" in
      (* … then the seeded employer signs in *)
      Board.sign_in "oasis";
      List.iter (fun p -> get p ~expect:[ status 200 ]) [ "/dashboard"; "/post"; "/org" ];
      List.iter (fun p -> get p ~expect:[ status 403 ]) [ "/apply/x"; "/applications"; "/searches" ];
      get "/" ~endpoint:"admin" ~expect:[ status 403 ];
      get theirs ~expect:[ status 404 ];
      get (theirs ^ "/edit") ~expect:[ status 404 ];
      let id = List.nth (String.split_on_char '/' theirs) 2 in
      submit "/dashboard" ~action:("/_do/den_moves/move?to_=withdraw&den=" ^ id) [] ~expect:[ status 404 ];
      get "/dashboard" ~expect:[ status 200; body_not_contains "Mirage keeper" ])

let%http "a moderator works the desk, not the board's private pages" =
 fun () ->
  check "moderator cells" (fun () ->
      Board.sign_in ~endpoint:"admin" "warden";
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains "The queue" ];
      List.iter (fun p -> get p ~expect:[ status 403 ]) [ "/dashboard"; "/post"; "/apply/x"; "/applications"; "/searches"; "/cv/x" ]);
  check "a wrong password on the desk keeps the way back" (fun () ->
      submit ~endpoint:"admin" "/login?next=%2Flistings%2Fx" ~action:"/login"
        [ ("login", "warden"); ("password", "nope"); ("next", "/listings/x") ]
        ~expect:[ status_3xx; header_is "location" "/login?error=1&next=%2Flistings%2Fx" ])
