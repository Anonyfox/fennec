(* Who may reach what — the matrix server.ml opens with, request by request. A den outside your patch is
   a 404 (never "forbidden", which would confirm it exists); a page your role can't use is a 403; a
   stranger is sent to sign in and brought back. Demo patches: rumi has the North Rim and Red Canyon,
   kit the Salt Flats, Oasis Belt and Dune Sea; ash only reads. *)
open Hunt.Http
module E2e = Fennec_e2e.Make (Hunt)

let%http "the role matrix" =
 fun () ->
  check "a stranger is sent to sign in — and told where they were going" (fun () ->
      get "/dens" ~expect:[ status_3xx; header_contains "location" "/login?next=%2Fdens" ];
      get "/export.csv" ~expect:[ status_3xx; header_contains "location" "/login" ];
      get "/login" ~expect:[ status 200; body_contains "Sign in" ]);

  check "signing in brings you to where you were headed" (fun () ->
      submit "/login?next=%2Fdeals" ~action:"/login" [ ("login", "kit"); ("password", "open-sesame"); ("next", "/deals") ]
        ~expect:[ status_3xx; header_is "location" "/deals" ]);

  check "a wrong password goes back to the door" (fun () ->
      submit "/login" [ ("login", "kit"); ("password", "nope") ]
        ~expect:[ status_3xx; header_contains "location" "/login?error=1" ];
      get "/login?error=1" ~expect:[ body_contains "didn't match anyone" ]);

  check "a form without its token is refused" (fun () ->
      post "/login" ~form:[ ("login", "kit"); ("password", "open-sesame") ] ~expect:[ status 403 ]);

  check "a rep: their own den opens, another's does not exist, and import is not theirs" (fun () ->
      Bb.sign_in "mara";
      let thorns = Bb.den_id "Den of Thorns" and cellar = Bb.den_id "Salt Cellar" in
      Bb.sign_in "rumi";
      get ("/dens/" ^ thorns) ~expect:[ status 200 ];
      get ("/dens/" ^ thorns ^ "/edit")
        ~expect:[ status 200; body_contains "Edit Den of Thorns"; body_contains {|value="Den of Thorns"|};
                  body_contains {|<option value="warren" selected|} ];
      get ("/dens/" ^ cellar) ~expect:[ status 404; body_contains "Not found"; body_not_contains "Salt Cellar" ];
      get ("/dens/" ^ cellar ^ "/edit") ~expect:[ status 404 ];
      get "/new" ~expect:[ status 200 ];
      get "/import" ~expect:[ status 403 ]);

  check "a viewer reads every den and changes none" (fun () ->
      Bb.sign_in "mara";
      let cellar = Bb.den_id "Salt Cellar" in
      Bb.sign_in "ash";
      get ("/dens/" ^ cellar) ~expect:[ status 200 ];
      get ("/dens/" ^ cellar ^ "/edit") ~expect:[ status 403 ];
      get "/new" ~expect:[ status 403 ];
      get "/import" ~expect:[ status 403 ]);

  check "a manager reaches everything" (fun () ->
      Bb.sign_in "mara";
      let cellar = Bb.den_id "Salt Cellar" in
      get ("/dens/" ^ cellar ^ "/edit") ~expect:[ status 200 ];
      get "/new" ~expect:[ status 200; body_contains {|name="owner"|} ];
      get "/import" ~expect:[ status 200; body_contains "Import a spreadsheet" ]);

  check "a rep's new den has no owner picker — it is theirs" (fun () ->
      Bb.sign_in "rumi";
      get "/new" ~expect:[ status 200; body_not_contains {|name="owner"|} ])

(* the same matrix on the live connection: what a hand-made client would get *)
let%http "what the socket gives away" =
 fun () ->
  let owners name = List.map (fun (_, d) -> Yojson.Safe.Util.(member "owner" d |> to_string)) (E2e.published name) |> List.sort_uniq compare in
  check "a stranger has no socket at all" (fun () ->
      get "/websocket" ~expect:[ status_3xx; header_contains "location" "/login" ]
        ~headers:[ ("Upgrade", "websocket"); ("Connection", "Upgrade"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==") ]);
  check "a rep: their own dens" (fun () ->
      Bb.sign_in "rumi";
      assert (List.length (owners "book.dens") = 1);
      assert (Result.is_error (E2e.called "no.such.method")));
  check "the manager: everyone's" (fun () ->
      Bb.sign_in "mara";
      assert (List.length (owners "book.dens") > 1))
