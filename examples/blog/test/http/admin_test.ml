(* The author's desk over a LIVE server: the admin host is gated by HTTP Basic auth, and a create round-
   trips all the way to the public press. Exercises the whole write path — auth, POST /save, slug
   generation, publish/unpublish — and re-confirms drafts-never-leak on an article that WAS public. *)
open Fennec_hunt.Http

(* base64("vera:correct-horse") — the demo desk credentials *)
let auth = ("authorization", "Basic dmVyYTpjb3JyZWN0LWhvcnNl")

let%http "the desk is gated, and a create round-trips to the public site" =
 fun () ->
  check "an anonymous desk request → 401 with a Basic challenge" (fun () ->
      get "/" ~host:"admin.localhost" ~expect:[ status 401; header_contains "www-authenticate" "Basic" ]);

  check "an authed desk request → the article list (drafts first)" (fun () ->
      get "/" ~host:"admin.localhost" ~headers:[ auth ]
        ~expect:[ status 200; body_contains "Articles"; body_contains "Draft" ]);

  check "POST /save (published) → the article appears on the PUBLIC press, Markdown and all" (fun () ->
      post "/save" ~host:"admin.localhost" ~headers:[ auth ]
        ~form:[ ("title", "An HTTP-Made Dispatch"); ("body", "# Filed\n\nOver **the wire**."); ("tags", "test");
                ("draft", "") ]
        ~expect:[ status_3xx ];
      get "/post/an-http-made-dispatch"
        ~expect:[ status 200; body_contains "An HTTP-Made Dispatch"; body_contains "<strong>the wire</strong>" ]);

  check "POST /unpublish → the public slug 404s again (drafts never leak, even after the fact)" (fun () ->
      post "/unpublish/an-http-made-dispatch" ~host:"admin.localhost" ~headers:[ auth ] ~expect:[ status_3xx ];
      get "/post/an-http-made-dispatch" ~expect:[ status 404 ])
