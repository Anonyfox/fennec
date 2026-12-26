(* THE ROLE MATRIX + TENANCY — server.ml's header draws the table; this proves every cell over a live
   server. A guest is sent to sign in (and remembers where they were headed); a scout and a builder see
   the pack but not the alpha's pages (403); the alpha sees everything; and someone from ANOTHER pack
   gets 404 for every path into this one — never a 403, which would confirm the pack exists. *)
open Hunt.Http

let pack_pages pack = [ "/p/" ^ pack; "/p/" ^ pack ^ "/members" ]
let alpha_pages pack = [ "/p/" ^ pack ^ "/settings"; "/p/" ^ pack ^ "/upgrade"; "/p/" ^ pack ^ "/danger" ]

let%http "a guest gets the ways in, and is sent to sign in for everything else" =
 fun () ->
  check "the ways in are open" (fun () ->
      List.iter (fun p -> Pb.get p ~expect:[ status 200 ]) [ "/login"; "/signup"; "/invite/not-a-token" ]);
  check "every private page sends a guest to sign in — remembering where they were headed" (fun () ->
      List.iter
        (fun p -> Pb.get p ~expect:[ status_3xx; header_is "location" ("/login?next=" ^ url_encode p) ])
        [ "/"; "/new"; "/me"; "/p/anything"; "/p/anything/members"; "/p/anything/settings" ]);
  check "a guest has no socket" (fun () ->
      get "/websocket" ~endpoint:"app" ~expect:[ status_3xx; header_contains "location" "/login" ]
        ~headers:[ ("Upgrade", "websocket"); ("Connection", "Upgrade"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==") ]);
  check "the marketing face is public and indexable; the app is not" (fun () ->
      Pb.get ~endpoint:"web" "/" ~expect:[ status 200; body_contains "Packboard" ];
      Pb.get ~endpoint:"web" "/robots.txt" ~expect:[ status 200; body_contains "Allow: /" ];
      Pb.get "/robots.txt" ~expect:[ status 200; body_contains "Disallow: /" ]);
  check "a POST without the CSRF token is refused" (fun () ->
      Pb.post "/new" ~form:[ ("name", "Sneaky"); ("first_board", "x") ] ~expect:[ status 403 ])

let%http "a scout and a builder see the pack, never the alpha's pages" =
 fun () ->
  check "a scout" (fun () ->
      let pack = Pb.crew () in
      Pb.sign_in "kit";
      List.iter (fun p -> Pb.get p ~expect:[ status 200 ]) (pack_pages pack);
      List.iter (fun p -> Pb.get p ~expect:[ status 403; body_contains "<h1>Not possible</h1>"; body_contains "alpha"; body_contains "/_apps/door/main.css" ]) (alpha_pages pack);
      (* the members page shows the pack but none of the alpha's controls *)
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "sable"; body_not_contains "do=set_role"; body_not_contains "Send invite"; body_not_contains "Danger zone" ]);
  check "a builder" (fun () ->
      let pack = Pb.crew () in
      Pb.sign_in "rumi";
      List.iter (fun p -> Pb.get p ~expect:[ status 200 ]) (pack_pages pack);
      List.iter (fun p -> Pb.get p ~expect:[ status 403 ]) (alpha_pages pack);
      (* bypassing the UI doesn't help: the server re-checks every row action *)
      Pb.submit ("/p/" ^ pack ^ "/members") ~action:("/p/" ^ pack ^ "/members") [ ("email", "x@dens.example"); ("role", "builder") ]
        ~expect:[ status 422; body_contains "alpha can do that" ])

let%http "the alpha runs the pack" =
 fun () ->
  check "every page" (fun () ->
      let pack = Pb.as_alpha () in
      List.iter (fun p -> Pb.get p ~expect:[ status 200 ]) (pack_pages pack @ alpha_pages pack @ [ "/me"; "/new" ]);
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "Send invite"; body_contains {|aria-label="Role for rumi"|}; body_contains "Danger zone" ]);
  check "renaming the pack, and an empty name answered in words" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.submit ("/p/" ^ pack ^ "/settings") [ ("name", "  ") ] ~expect:[ status 422; body_contains "Give the pack a name" ];
      Pb.submit ("/p/" ^ pack ^ "/settings") [ ("name", "Sandstone Crew") ] ~expect:[ status_3xx; header_is "location" ("/p/" ^ pack ^ "/settings") ])

let%http "the buttons of the members page" =
 fun () ->
  let members = fun pack -> "/p/" ^ pack ^ "/members" in
  let press pack link fields = Pb.submit (members pack) ~action:(members pack ^ link) fields ~expect:[ status_3xx; header_is "location" (members pack) ] in
  let user_of name =
    let body = response_body () in
    let row = Option.get (index_of body ("data-mate=\"" ^ name ^ "\"")) in
    let key = "user=" in
    let from = Option.get (index_of ~from:row body key) + String.length key in
    String.sub body from (String.index_from body from '"' - from)
  in
  check "a role is changed, said on the page, and changed back" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.get (members pack);
      let rumi = user_of "rumi" in
      press pack ("?do=set_role&user=" ^ rumi) [ ("role", "scout") ];
      Pb.get (members pack) ~expect:[ body_contains "rumi is now" ];
      press pack ("?do=set_role&user=" ^ rumi) [ ("role", "builder") ]);
  check "a role that is none changes nothing, and is said" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.get (members pack);
      press pack ("?do=set_role&user=" ^ user_of "rumi") [ ("role", "king") ];
      Pb.get (members pack) ~expect:[ body_contains {|role="alert"|}; body_not_contains "rumi is now" ]);
  check "an action that the page does not have is not there, and looking at a link does nothing" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.submit (members pack) ~action:(members pack ^ "?do=delete_all") [] ~expect:[ status 404 ];
      Pb.get (members pack ^ "?do=remove&user=anyone") ~expect:[ status 200 ])

let%http "another pack's member reaches nothing of this one" =
 fun () ->
  check "every path is a 404 — the same as a pack that doesn't exist" (fun () ->
      let pack = Pb.crew () in
      Pb.sign_in "vex";
      List.iter (fun p -> Pb.get p ~expect:[ status 404 ]) (pack_pages pack @ alpha_pages pack @ [ "/p/" ^ pack ^ "/b/anything"; "/welcome/" ^ pack ]);
      Pb.get "/p/no-such-pack" ~expect:[ status 404; body_contains "Nothing here" ];
      (* the row actions too, token and all *)
      Pb.submit "/me" ~action:("/p/" ^ pack ^ "/members?do=remove&user=anyone") [] ~expect:[ status 404 ];
      (* and their own front door is their own pack *)
      let mine = Pb.my_pack () in
      if mine = pack then failwith "vex was sent into Sandstone Crew")
