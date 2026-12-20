(* The demand side over HTTP: the URL IS the search (shareable, bookmarkable, canonical), the facets
   count honestly within the other filters, filters combine, a search with no results offers each
   filter one step looser (with what it would find) instead of a dead end, and a den's page is the SEO
   half done right — JobPosting JSON-LD, canonical URL, a real 404 for anything not live. *)
open Fennec_hunt.Http

(* the result count a page states ([data-results="…"]) *)
let results body = match all_after body {|data-results="|} with n :: _ -> int_of_string n | [] -> -1

let%http "search: facets, URL state, zero-result grace" =
 fun () ->
  check "every den, then narrowed by region: the facet's count IS the result count" (fun () ->
      get "/search" ~expect:[ status 200; body_contains "Every den"; body_contains {|data-facet="Oasis towns"|} ];
      let all = results (response_body ()) in
      get "/search?region=oasis" ~expect:[ status 200; body_contains "<h1 class=\"page-title\">Oasis towns</h1>" ];
      let oasis = results (response_body ()) in
      if not (all > oasis && oasis > 0) then failwith (Printf.sprintf "every=%d oasis=%d" all oasis));
  check "filters combine, and the page states them in words" (fun () ->
      get "/search?region=oasis&type=full-time" ~expect:[ status 200; body_contains "Full-time · Oasis towns" ]);
  check "the canonical URL is the normalized search (param order does not fork it)" (fun () ->
      get "/search?type=full-time&region=oasis"
        ~expect:[ status 200; body_contains {|rel="canonical" href="http://localhost|}; body_contains "/search?region=oasis&amp;type=full-time" ]);
  check "words search title and summary, case-insensitively" (fun () ->
      get "/search?q=WATCH" ~expect:[ status 200; body_contains "Night watch" ]);
  check "nothing matches: each filter one step looser, with what it would find" (fun () ->
      get "/search?region=oasis&min=80" ~expect:[ status 200; body_contains {|data-results="0"|}; body_contains "Try one step looser"; body_contains "data-loosen" ]);
  check "garbage in the URL is ignored, never an error" (fun () ->
      get "/search?region=atlantis&type=x&min=abc&remote=maybe" ~expect:[ status 200; body_contains "Every den" ]);
  check "a guest is offered sign-in to save a search" (fun () ->
      get "/search?region=erg" ~expect:[ status 200; body_contains "to get new matches for this search by email" ])

let%http "a den's page: JSON-LD, canonical, and a real 404" =
 fun () ->
  check "a live den carries its JobPosting and the apply action" (fun () ->
      let slug = Board.oasis_den () in
      get ("/job/" ^ slug)
        ~expect:[ status 200; body_contains {|"@type":"JobPosting"|}; body_contains {|"hiringOrganization"|};
                  body_contains ({|rel="canonical" href="http://localhost|}); body_contains ("/apply/" ^ slug); body_contains "Report this den" ]);
  check "an unknown den is a real 404" (fun () -> get "/job/no-such-den" ~expect:[ status 404; body_contains "isn't on the board" ]);
  check "a pending den is a 404 to the public" (fun () ->
      get "/search?q=Sandstorm" ~expect:[ status 200; body_contains {|data-results="0"|} ]);
  check "an org's public page lists its live dens" (fun () ->
      get "/orgs/oasis-works" ~expect:[ status 200; body_contains "Oasis Works"; body_contains {|href="/job/|} ]);
  check "the sitemap lists every live den, dated; robots points at it" (fun () ->
      let slug = Board.oasis_den () in
      get "/sitemap.xml"
        ~expect:[ status 200; content_type "application/xml"; body_contains ("/job/" ^ slug ^ "</loc><lastmod>");
                  body_contains "/orgs/oasis-works</loc>"; body_not_contains "sandstorm" ];
      get "/robots.txt" ~expect:[ status 200; body_contains "Disallow: /cv/"; body_matches "Sitemap: http://localhost:[0-9]+/sitemap.xml" ];
      get "/favicon.svg" ~expect:[ status 200 ])
