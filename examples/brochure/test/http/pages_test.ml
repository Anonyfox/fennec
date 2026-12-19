(* The public pages over a LIVE server: each renders 200 HTML with its content; the homepage carries its
   SEO metadata; an unmatched URL is a REAL 404 (not a soft-404) with the custom body; the shared pipeline
   sets the security headers. Pure GETs, no state — one suite, several checks. *)
open Fennec_hunt.Http

let%http "public pages render, carry SEO, and 404 correctly" = fun () ->
  check "GET / renders the homepage" (fun () ->
      get "/" ~expect:[ status 200; is_html; body_contains "Sandpaw Coffee"; body_contains "Signature roasts"; body_contains "Build your blend" ]);

  check "GET /roasts renders the roasts page" (fun () ->
      get "/roasts" ~expect:[ status 200; is_html; body_contains "Our roasts"; body_contains "Dune Dust" ]);

  check "the homepage carries its SEO metadata (title, OG, canonical link, JSON-LD)" (fun () ->
      get "/"
        ~expect:
          [ status 200;
            body_contains "<title";
            body_contains {|property="og:title"|};
            body_contains {|rel="canonical"|};
            body_contains {|href="https://sandpaw.example/"|};
            body_contains "application/ld+json";
            body_contains "CafeOrCoffeeShop" ]);

  check "an unmatched URL is a REAL 404 with the custom body (not a soft-404)" (fun () ->
      get "/no-such-trail" ~expect:[ status 404; is_html; body_contains "Lost in the dunes";
                                     (* the tail binds without a leading slash: one "/", never "//" *)
                                     body_contains "<code>/no-such-trail</code>" ]);

  check "the shared pipeline sets the security headers" (fun () ->
      get "/" ~expect:[ status 200; header_is "x-content-type-options" "nosniff"; header_is "x-frame-options" "SAMEORIGIN" ])
