(* The author's desk over a LIVE server. The desk PAGES are gated by the Accounts SESSION login
   (Accounts.gate redirects an anonymous browser to /login; the same session cookie authenticates the
   DDP socket, so the publication `all_articles` feeds the desk its drafts). The WRITES are now
   authorized DDP methods (web/methods/), so there are no write routes to POST — the write path is proven
   at the method level in ../core/test_writes.ml. Here we pin the page gate + that a signed-in desk renders
   the article list. The desk is the app's [admin] endpoint, so [~endpoint:"admin"] addresses it BY NAME
   (the harness maps the name to its port — no host header, no port here). Each `check` gets a fresh cookie
   jar, so an authed check logs in first. *)
open Hunt.Http

let login () =
  submit "/login" ~endpoint:"admin" [ ("login", "vera"); ("password", "correct-horse") ]
    ~expect:[ status_3xx; header_is "location" "/" ]

let%http "the desk pages are session-gated behind the login" =
 fun () ->
  check "an anonymous desk request redirects to /login" (fun () ->
      get "/" ~endpoint:"admin" ~expect:[ status_3xx; header_contains "location" "/login" ]);

  check "nor is there a socket, which would bring the drafts" (fun () ->
      get "/websocket" ~endpoint:"admin" ~expect:[ status_3xx; header_contains "location" "/login" ]
        ~headers:[ ("Upgrade", "websocket"); ("Connection", "Upgrade"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==") ]);

  check "the sign-in page is the desk's own, CSRF-tokened, and remembers where you were headed" (fun () ->
      get "/new" ~endpoint:"admin" ~expect:[ status_3xx; header_is "location" "/login?next=%2Fnew" ];
      get "/login?next=%2Fnew" ~endpoint:"admin"
        ~expect:[ status 200; body_contains {|name="login"|}; body_contains "_csrf_token"; body_not_contains "Sign out" ];
      submit "/login?next=%2Fnew" ~endpoint:"admin" [ ("login", "vera"); ("password", "correct-horse") ]
        ~expect:[ status_3xx; header_is "location" "/new" ]);

  check "a sign-in without the page's token is refused" (fun () ->
      post "/login" ~endpoint:"admin" ~form:[ ("login", "vera"); ("password", "correct-horse") ] ~expect:[ status 403 ]);

  check "a wrong password comes back to the sign-in with the error" (fun () ->
      submit "/login" ~endpoint:"admin" [ ("login", "vera"); ("password", "nope") ]
        ~expect:[ status 422; body_contains "Wrong username or password" ]);

  check "after login the desk renders the article list" (fun () ->
      login ();
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains "Articles"; body_contains "Sign out" ]);

  check "signing out is a POST that ends the session" (fun () ->
      login ();
      submit "/" ~endpoint:"admin" ~action:"/_do/sign_out/leave" [] ~expect:[ status_3xx; header_is "location" "/login" ];
      get "/" ~endpoint:"admin" ~expect:[ status_3xx; header_contains "location" "/login" ])

(* The press is declared [Fennec.anonymous], and both endpoints share this localhost cookie: a signed-in
   author reading the PUBLIC site is a stranger there. The draft stays a 404, and the press pages are not
   marked private — they are the same for everyone, so a shared cache may keep them. *)
let%http "the author's cookie on the public press changes nothing" =
 fun () ->
  check "signed in, a draft is still a 404 on the press" (fun () ->
      login ();
      get "/post/draft-notes-on-the-flood-chamber" ~endpoint:"web" ~expect:[ status 404; body_contains "No such dispatch" ]);

  check "signed in, the press front page is the public one — not marked private" (fun () ->
      login ();
      get "/" ~endpoint:"web" ~expect:[ status 200; body_not_contains "Notes on the flood chamber"; no_header "cache-control" ]);

  check "the desk, by contrast, is personal: marked private" (fun () ->
      login ();
      get "/" ~endpoint:"admin" ~expect:[ status 200; header_is "cache-control" "private" ])
