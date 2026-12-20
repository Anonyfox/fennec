(* THE ROLE MATRIX + TENANCY — server.ml's header draws the table; this proves every cell over a live
   server. A guest is sent to sign in (and remembers where they were headed); a scout and a builder see
   the pack but not the alpha's pages (403); the alpha sees everything; and someone from ANOTHER pack
   gets 404 for every path into this one — never a 403, which would confirm the pack exists. *)
open Fennec_hunt.Http

let pack_pages pack = [ "/p/" ^ pack; "/p/" ^ pack ^ "/members" ]
let alpha_pages pack = [ "/p/" ^ pack ^ "/settings"; "/p/" ^ pack ^ "/upgrade"; "/p/" ^ pack ^ "/danger" ]

let%http "a guest gets the ways in, and is sent to sign in for everything else" =
 fun () ->
  check "the ways in are open" (fun () ->
      List.iter (fun p -> Pb.get p ~expect:[ status 200 ]) [ "/login"; "/signup"; "/invite/not-a-token" ]);
  check "every private page sends a guest to sign in — remembering where they were headed" (fun () ->
      List.iter
        (fun p -> Pb.get p ~expect:[ status 302; header_is "location" ("/login?next=" ^ Pb.enc p) ])
        [ "/"; "/new"; "/me"; "/p/anything"; "/p/anything/members"; "/p/anything/settings" ]);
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
      List.iter (fun p -> Pb.get p ~expect:[ status 403 ]) (alpha_pages pack);
      (* the members page shows the pack but none of the alpha's controls *)
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "sable"; body_not_contains "/role"; body_not_contains "Send invite" ]);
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
      Pb.get ("/p/" ^ pack ^ "/members") ~expect:[ status 200; body_contains "Send invite"; body_contains {|aria-label="Role for rumi"|} ]);
  check "renaming the pack, and an empty name answered in words" (fun () ->
      let pack = Pb.as_alpha () in
      Pb.submit ("/p/" ^ pack ^ "/settings") [ ("name", "  ") ] ~expect:[ status 422; body_contains "Give the pack a name" ];
      Pb.submit ("/p/" ^ pack ^ "/settings") [ ("name", "Sandstone Crew") ] ~expect:[ status 302; header_is "location" ("/p/" ^ pack ^ "/settings") ])

let%http "another pack's member reaches nothing of this one" =
 fun () ->
  check "every path is a 404 — the same as a pack that doesn't exist" (fun () ->
      let pack = Pb.crew () in
      Pb.sign_in "vex";
      List.iter (fun p -> Pb.get p ~expect:[ status 404 ]) (pack_pages pack @ alpha_pages pack @ [ "/p/" ^ pack ^ "/b/anything"; "/p/" ^ pack ^ "/welcome" ]);
      Pb.get "/p/no-such-pack" ~expect:[ status 404; body_contains "Nothing here" ];
      (* the row actions too, token and all *)
      Pb.get "/me" ~expect:[ status 200 ];
      let token = Pb.token_of (response_body ()) in
      Pb.post ("/p/" ^ pack ^ "/members/anyone/remove") ~form:[ ("_csrf_token", token) ] ~expect:[ status 404 ];
      (* and their own front door is their own pack *)
      let mine = Pb.my_pack () in
      if mine = pack then failwith "vex was sent into Sandstone Crew")
