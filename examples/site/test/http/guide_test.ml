(* Catalog routes: web/apps/main/guide/rest__.mlx is the route /guide/* (a NESTED catch-all is a real
   route), and not_found.mlx is what is shown for an address without a page. *)
open Hunt.Http

let%http "catalog routes (http)" = fun () ->
  check "a known one-segment tail renders its catalog page (200)" (fun () ->
    get "/guide/start" ~expect:[status 200; is_html; body_contains {|<h1>Getting started</h1>|}; body_contains {|class="guide"|}; body_contains {|class="nav|}]);

  check "a multi-segment tail is one lookup key" (fun () ->
    get "/guide/routing/catalogs" ~expect:[status 200; body_contains "Catalog routes"]);

  check "a tail missing from the catalog declines: the page's own view, with a real 404" (fun () ->
    get "/guide/nope" ~expect:[status 404; body_contains "Not in the guide"; body_contains "no guide page: nope"]);

  check "outside the catalog space, there is the not-found page (404)" (fun () ->
    get "/definitely/not/here" ~expect:[status 404; body_contains "no route: /definitely/not/here"]);

  check "specific routes still win over catch-alls" (fun () ->
    get "/products/7" ~expect:[status 200; body_contains "Product #7"])
