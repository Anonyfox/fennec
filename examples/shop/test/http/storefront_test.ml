(* The storefront over a live server: the catalog and its filters, the pack's math, checkout's happy and
   sad paths, and buyer accounts. JavaScript is off throughout — every flow is links and POSTs. The seed
   catalog (seed/catalog.ml) is the fixture: twelve products, the Ember Stove with ONE left. *)
open Hunt.Http

let%http "the catalog is crawlable: products, categories, structured data" =
 fun () ->
  check "home lists the gear" (fun () ->
      get "/" ~expect:[ status 200; is_html; body_contains "Ember Stove"; body_contains {|href="/gear/ember-stove"|} ]);
  check "a product page carries its price, JSON-LD offer and canonical link" (fun () ->
      get "/gear/ember-stove"
        ~expect:[ status 200; body_contains "$129.00"; body_contains {|"@type":"Product"|}; body_contains "InStock";
                  body_contains {|rel="canonical"|}; body_contains "Only 1 left" ]);
  check "a category lists only its own gear" (fun () ->
      get "/category/fire" ~expect:[ status 200; body_contains "Ember Stove"; body_not_contains "Signal Mirror" ]);
  check "an unknown product is a real 404" (fun () -> get "/gear/no-such-thing" ~expect:[ status 404 ]);
  check "an unknown category is a real 404" (fun () -> get "/category/hats" ~expect:[ status 404 ]);
  check "robots.txt keeps crawlers out of the pack and checkout" (fun () ->
      get "/robots.txt" ~expect:[ status 200; body_contains "Disallow: /cart"; body_contains "Disallow: /checkout" ])

let%http "search: text, category, price band and in-stock filters combine" =
 fun () ->
  check "text matches the name" (fun () ->
      get "/search" ~query:[ ("q", "stove") ] ~expect:[ status 200; body_contains "Ember Stove"; body_not_contains "Signal Mirror" ]);
  check "category narrows" (fun () ->
      get "/search" ~query:[ ("cat", "signals") ] ~expect:[ body_contains "Signal Mirror"; body_not_contains "Ember Stove" ]);
  check "a price band drops what costs more" (fun () ->
      get "/search" ~query:[ ("max", "25") ] ~expect:[ status 200; body_not_contains "Ember Stove" ]);
  check "text + a category that doesn't hold it finds nothing" (fun () ->
      get "/search" ~query:[ ("q", "stove"); ("cat", "water") ] ~expect:[ status 200; body_not_contains "Ember Stove" ]);
  check "the filter form echoes the query back" (fun () ->
      get "/search" ~query:[ ("q", "mirror"); ("in_stock", "1") ] ~expect:[ body_contains {|value="mirror"|} ])

let%http "the pack: adding, merging, totals, shipping" =
 fun () ->
  check "an empty pack says so" (fun () -> get "/cart" ~expect:[ status 200; body_contains "Find some gear" ]);
  check "adding twice merges into one line; flat shipping under the threshold" (fun () ->
      Fsc.add_to_pack "signal-mirror";
      Fsc.add_to_pack "signal-mirror";
      get "/cart" ~expect:[ status 200; body_matches {|data-cart-count="[^>]*>2<|}; body_contains "$9.00" ]);
  check "a POST without the CSRF token is refused" (fun () ->
      get "/" ~expect:[ status 200 ];
      post "/_do/add_to_pack/add?slug=signal-mirror" ~form:[ ("qty", "1") ] ~expect:[ status 403 ]);
  check "setting a line to 0 removes it" (fun () ->
      Fsc.add_to_pack "signal-mirror";
      submit "/cart" ~action:"?do=set&slug=signal-mirror" [ ("qty", "0") ] ~expect:[ status 303; header_is "location" "/cart" ];
      get "/cart" ~expect:[ body_contains "Find some gear" ])

let%http "checkout: an order is placed, the pack empties, the stock drops" =
 fun () ->
  check "a guest checks out the last stove" (fun () ->
      Fsc.add_to_pack "ember-stove";
      submit "/checkout" (Fsc.buyer "rumi@dunes.example") ~expect:[ status_3xx; header_contains "location" "/orders/" ];
      get (header "location") ~expect:[ status 200; body_contains "FSC-"; body_contains "Awaiting payment"; body_contains "$138.00" ];
      get "/cart" ~expect:[ body_contains "Find some gear" ];
      Fsc.mailed [ {|"to":"Rumi Fennec <rumi@dunes.example>"|}; "we've got it"; "1 × Ember Stove"; "/orders/" ]);
  check "…and the stove is now sold out" (fun () ->
      get "/gear/ember-stove" ~expect:[ body_contains "Sold out"; body_contains "OutOfStock" ]);
  check "a bad email comes back to the form with the error, nothing placed" (fun () ->
      Fsc.add_to_pack "den-bivvy";
      submit "/checkout" (("email", "not-an-email") :: List.tl (Fsc.buyer "")) ~expect:[ status 422 ];
      get "/cart" ~expect:[ body_contains "Den Bivvy" ]);
  check "an empty pack has nothing to check out, and a forced POST is refused" (fun () ->
      get "/checkout" ~expect:[ status 200; body_contains "Your pack is empty" ];
      submit "/gear/den-bivvy" ~action:"/checkout" (Fsc.buyer "rumi@dunes.example") ~expect:[ status 422 ])

let%http "accounts are optional and gather a buyer's orders" =
 fun () ->
  check "a guest's /account asks them to sign in" (fun () -> get "/account" ~expect:[ status 200; body_contains "Sign in to see" ]);
  check "sign up, order while signed in, and the order is on the account" (fun () ->
      submit "/signup" [ ("email", "sand@dunes.example"); ("password", "sandstorm-test-1") ]
        ~expect:[ status_3xx; header_contains "location" "/account" ];
      Fsc.add_to_pack "signal-mirror";
      submit "/checkout" (Fsc.buyer "sand@dunes.example") ~expect:[ status_3xx ];
      get "/account" ~expect:[ status 200; body_contains {|data-order="FSC-|} ]);
  check "the same email can't open a second account" (fun () ->
      submit "/signup" [ ("email", "sand@dunes.example"); ("password", "sandstorm-test-1") ]
        ~expect:[ status 422; body_contains "already an account" ]);
  check "a wrong password comes back with the error flag" (fun () ->
      submit "/login" [ ("login", "sand@dunes.example"); ("password", "wrong-wrong") ]
        ~expect:[ status_3xx; header_contains "location" "/login?error=1" ]);
  check "a forgotten password: the mailed link sets a new one, once, and signs in" (fun () ->
      submit "/forgot" [ ("email", "nobody@dunes.example") ] ~expect:[ status 200; body_contains "Look at your mail" ];
      submit "/forgot" [ ("email", "sand@dunes.example") ] ~expect:[ status 200; body_contains "Look at your mail" ];
      let link =
        eventually (fun () ->
            get "/_fennec/mailbox/messages.json" ~expect:[ body_matches {|/reset-password\?token=[A-Za-z0-9._~%-]+|}; body_not_contains "nobody@dunes.example" ];
            Fsc.link_to "/reset-password" (response_body ()))
      in
      let set ?follow password ~expect = submit ?follow ~expect link ~action:"/reset-password" [ ("password", password) ] in
      set "short" ~expect:[ status 422 ];
      set "sandstorm-test-2" ~follow:true ~expect:[ status 200; body_contains "Your new password is set"; body_contains {|data-order="FSC-|} ];
      set "sandstorm-test-3" ~expect:[ status 422; body_contains "used already" ];
      submit "/login" [ ("login", "sand@dunes.example"); ("password", "sandstorm-test-2") ]
        ~expect:[ status_3xx; header_contains "location" "/account" ])
