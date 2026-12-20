(* The author's desk over a LIVE server. The desk PAGES are gated by the Accounts SESSION login
   (require_author redirects an anonymous browser to /login; the same session cookie authenticates the
   DDP socket, so the authorized `articles` publication feeds the desk its drafts). The WRITES are now
   authorized DDP methods (web/methods/), so there are no write routes to POST — the write path is proven
   at the method level in ../core/test_writes.ml. Here we pin the page gate + that a signed-in desk renders
   the article list. The desk is the app's [admin] endpoint, so [~endpoint:"admin"] addresses it BY NAME
   (the harness maps the name to its port — no host header, no port here). Each `check` gets a fresh cookie
   jar, so an authed check logs in first. *)
open Fennec_hunt.Http

let login () =
  post "/login" ~endpoint:"admin"
    ~form:[ ("username", "vera"); ("password", "correct-horse") ]
    ~expect:[ status 302; header_contains "location" "/" ]

let%http "the desk pages are session-gated behind the login" =
 fun () ->
  check "an anonymous desk request redirects to /login" (fun () ->
      get "/" ~endpoint:"admin" ~expect:[ status 302; header_contains "location" "/login" ]);

  check "after login the desk renders the article list" (fun () ->
      login ();
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains "Articles" ])

