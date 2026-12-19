(* The public pages over a LIVE server: each renders 200 HTML with its content; the homepage carries its
   SEO metadata; an unmatched URL is a REAL 404 (not a soft-404) with the custom body; the shared pipeline
   sets the security headers. Pure GETs, no state — one suite, several checks. *)
open Fennec_hunt.Http

let%http "public pages render, carry SEO, and 404 correctly" = fun () ->
  check "GET / renders the homepage" (fun () ->
      get "/" ~expect:[ status 200; is_html; body_contains "Sandpaw Coffee"; body_contains "Signature roasts"; body_contains "Build your blend" ]);

  check "GET /roasts renders the roasts page" (fun () ->
      get "/roasts" ~expect:[ status 200; is_html; body_contains "Our roasts"; body_contains "Dune Dust" ]);

  (* a STATIC app: no page loads an app bundle; only the page with an island loads the islands bundle *)
  check "the homepage SSRs its island inside a marker and loads ONLY the islands bundle" (fun () ->
      get "/"
        ~expect:
          [ status 200;
            body_contains {|<fennec-island data-island="blend_builder"|};
            body_contains {|<script src="/_apps/fennec_islands/main.js" defer>|};
            body_not_contains "/_apps/sandpaw/main.js";
            body_not_contains {|id="app"|} ]);

  check "a page without an island ships no JavaScript at all" (fun () ->
      get "/roasts" ~expect:[ status 200; body_not_contains "<script"; body_not_contains "fennec-island" ]);

  (* the session + CSRF paws are scoped to /contact (Paw.under): the marketing pages set no cookie *)
  check "a marketing page sets no cookie" (fun () ->
      get "/" ~expect:[ status 200; no_header "set-cookie" ];
      get "/roasts" ~expect:[ status 200; no_header "set-cookie" ]);

  check "the islands bundle is served" (fun () ->
      get "/_apps/fennec_islands/main.js" ~expect:[ status 200; body_contains "fennec-island" ]);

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
