(* End-to-end proof of the server-rendered contact HANDLER against a live server: GET renders the
   page + form (static HTML, no JS bundle); POST reads typed input + validates over the Sift model,
   CSRF-gates the write, and flashes through a redirect (post-redirect-get). Each [check] gets its own
   cookie jar, so the session/CSRF state never bleeds between them. *)
open Fennec_hunt.Http

let%http "contact handler: server-rendered form, typed POST, CSRF + validation + flash" = fun () ->
  check "GET /contact renders a static HTML page with the form (no JS bundle)" (fun () ->
      get "/contact"
        ~expect:
          [ status 200; is_html; body_contains "Say hello"; body_contains {|name="name"|};
            body_contains {|type="email"|}; body_contains "_csrf_token"; body_not_contains "<script" ]);

  check "POST without a CSRF token is rejected (403)" (fun () ->
      post "/contact" ~form:[ ("name", "Sandy"); ("email", "s@dunes.test"); ("message", "hi there") ] ~expect:[ status 403 ]);

  check "a valid POST redirects (PRG) and the flash shows on the next page" (fun () ->
      submit "/contact" [ ("name", "Sandy Paws"); ("email", "sandy@dunes.test"); ("message", "Do you ship to the desert?") ]
        ~follow:true ~expect:[ status 200; body_contains "Thanks, Sandy Paws" ]);

  check "an empty POST re-renders the form with the codec's per-field errors (422)" (fun () ->
      submit "/contact" [ ("name", ""); ("email", ""); ("message", "") ]
        ~expect:[ status 422; body_contains "must not be empty" ]);

  check "an invalid email is rejected with the HUMAN message, submitted input preserved (422)" (fun () ->
      submit "/contact" [ ("name", "Sandy"); ("email", "not-an-email"); ("message", "a long enough message") ]
        ~expect:[ status 422; body_contains "must be a valid email address"; body_contains {|value="Sandy"|} ]);

  check "no cross-request <head> leak: /contact does not inherit the homepage's OG tags" (fun () ->
      get "/";
      get "/contact" ~expect:[ status 200; body_not_contains "CafeOrCoffeeShop" ])
