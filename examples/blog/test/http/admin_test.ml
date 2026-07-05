(* The author's desk over a LIVE server. The desk is gated by the Accounts SESSION login (a cookie the
   /ddp socket also reads, so the authorized `articles` publication feeds the desk drafts). Exercises the
   whole write path — login, POST /save, slug generation — and confirms an anonymous request can neither
   view the desk nor write. Each `check` gets a fresh cookie jar, so an authed check logs in first. *)
open Fennec_hunt.Http

let login () =
  post "/login" ~host:"admin.localhost"
    ~form:[ ("username", "vera"); ("password", "correct-horse") ]
    ~expect:[ status 302; header_contains "location" "/" ]

let%http "the desk is session-gated, and a write round-trips to the public site" =
 fun () ->
  check "an anonymous desk request redirects to /login" (fun () ->
      get "/" ~host:"admin.localhost" ~expect:[ status 302; header_contains "location" "/login" ]);

  check "after login the desk renders the article list" (fun () ->
      login ();
      get "/" ~host:"admin.localhost" ~expect:[ status 200; body_contains "Articles" ]);

  check "an authed POST /save publishes an article the PUBLIC press then serves" (fun () ->
      login ();
      post "/save" ~host:"admin.localhost"
        ~form:[ ("title", "An HTTP-Made Dispatch"); ("body", "# Filed\n\nOver **the wire**."); ("tags", "test");
                ("draft", "") ]
        ~expect:[ status 302 ];
      get "/post/an-http-made-dispatch"
        ~expect:[ status 200; body_contains "An HTTP-Made Dispatch"; body_contains "<strong>the wire</strong>" ]);

  check "an ANONYMOUS write is blocked by the gate — nothing is created" (fun () ->
      post "/save" ~host:"admin.localhost" ~form:[ ("title", "Sneaky"); ("draft", "") ]
        ~expect:[ status 302; header_contains "location" "/login" ];
      get "/post/sneaky" ~expect:[ status 404 ])
