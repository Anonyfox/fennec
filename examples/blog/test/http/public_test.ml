(* The public press over a LIVE server. The headline is DRAFTS-NEVER-LEAK: a known seed draft 404s
   publicly AND is absent from the feed — the classic CMS bug, pinned by a test. Plus: published pages
   render their Markdown, the feed is valid typed RSS, tag/author pages work, an unknown slug is a real
   404, and pagination handles the last-page edge. Pure GETs against the seeded magazine. *)
open Hunt.Http

let%http "the public read side renders — and drafts never leak" =
 fun () ->
  check "GET / lists published articles, newest first" (fun () ->
      get "/"
        ~expect:
          [ status 200; is_html; body_contains "The Burrow Post"; body_contains "The morning the dunes moved";
            body_contains "Vera Swift";
            (* reading needs no bundle: the press is a static app — the articles are in the HTML, no script *)
            html_has_no "script" ]);

  check "a published article renders its Markdown body (an ordered list → <ol>)" (fun () ->
      get "/post/shoring-a-tunnel-that-wants-to-close"
        ~expect:[ status 200; is_html; body_contains "Shoring a tunnel"; html_has "ol" ]);

  check "DRAFTS NEVER LEAK — a known draft slug is a real 404 publicly" (fun () ->
      get "/post/draft-notes-on-the-flood-chamber" ~expect:[ status 404; body_contains "No such dispatch" ]);

  check "an unknown slug is a real 404 (no fuzzy redirect)" (fun () ->
      get "/post/no-such-dispatch-at-all" ~expect:[ status 404 ]);

  check "a text of private/ is a page, and its name leads nowhere else" (fun () ->
      get "/about/writing-for-us" ~expect:[ status 200; html_has "h1"; body_contains "Write for us — The Burrow Post" ];
      get "/about/nobody" ~expect:[ status 404 ];
      get "/about/..%2F..%2Fserver" ~expect:[ status 404 ]);

  check "the RSS feed is valid typed RSS and EXCLUDES drafts" (fun () ->
      get "/feed.xml"
        ~expect:
          [ status 200; header_contains "content-type" "application/rss+xml"; body_contains "<rss";
            body_contains "The morning the dunes moved"; body_not_contains "draft-notes-on-the-flood-chamber" ]);

  check "tag + author pages render; an unknown author is a real 404" (fun () ->
      get "/tag/engineering" ~expect:[ status 200; body_contains "#engineering"; body_contains "Shoring a tunnel" ];
      get "/post/the-hawk-schedule" ~expect:[ status 200; body_contains {|href="/tag/sky%20%26%20sand"|} ];
      get "/tag/sky%20%26%20sand" ~expect:[ status 200; body_contains "#sky &amp; sand"; body_contains "The hawk schedule" ];
      get "/authors/vera" ~expect:[ status 200; body_contains "Vera Swift"; body_contains "Field correspondent" ];
      get "/authors/nobody-here" ~expect:[ status 404 ]);

  check "pagination: page 2 renders; a page past the end is a clean, empty last page" (fun () ->
      get "/page/2" ~expect:[ status 200; body_contains "Page 2" ];
      get "/page/99" ~expect:[ status 200; body_contains "presses are quiet" ])
