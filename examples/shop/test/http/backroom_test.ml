(* The back room (the [admin] endpoint) over a live server: the shopkeeper gate, the order state machine
   driven through its one POST route, restocking, and the product editor. The dev boot seeds the
   shopkeeper (server.ml setup) — a local, throwaway test account. *)
open Fennec_hunt.Http

let sign_in () =
  Form.submit ~endpoint:"admin" "/login" [ ("login", "shopkeeper"); ("password", "open-sesame") ]
    ~expect:[ status 302; header_is "location" "/" ]

(* place a guest order on the storefront; its back-room path *)
let place_order slug =
  Form.add_to_pack slug;
  Form.submit "/checkout" (Form.buyer "rumi@dunes.example") ~expect:[ status 302 ];
  header "location"

let move path action ~expect = Form.submit ~endpoint:"admin" path ~action:(path ^ "/move") [ ("action", action) ] ~expect

let%http "the back room is the shopkeeper's" =
 fun () ->
  check "an anonymous visit is sent to sign in" (fun () ->
      get "/" ~endpoint:"admin" ~expect:[ status 302; header_contains "location" "/login" ]);
  check "a buyer account is not a shopkeeper" (fun () ->
      Form.submit "/signup" [ ("email", "buyer@dunes.example"); ("password", "buyer-test-pass") ] ~expect:[ status 302 ];
      Form.submit ~endpoint:"admin" "/login" [ ("login", "buyer@dunes.example"); ("password", "buyer-test-pass") ]
        ~expect:[ status 302 ];
      get "/" ~endpoint:"admin" ~expect:[ status 302; header_contains "location" "/login" ]);
  check "the shopkeeper signs in and sees the board" (fun () ->
      sign_in ();
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains "Orders" ])

(* One check per suite below, each signing in ONCE: the login throttle (5 attempts / 10 s per IP, see
   Accounts.make) guards this endpoint in tests exactly as in production. *)
let%http "an order walks the state machine; illegal moves are refused" =
 fun () ->
  check "paid → shipped → delivered, cancel after shipping refused; cancelling restocks" (fun () ->
      let path = place_order "den-bivvy" in
      sign_in ();
      get path ~endpoint:"admin" ~expect:[ status 200; body_contains "Awaiting payment"; body_contains "Mark paid" ];
      move path "paid" ~expect:[ status 303; header_contains "location" "done=" ];
      move path "ship" ~expect:[ status 303; header_contains "location" "done=" ];
      get path ~expect:[ status 200; body_contains "On its way"; body_contains "Tracking number: DSRT" ];
      Form.mailed [ "payment received"; "is on its way"; "DSRT-" ];
      move path "cancel" ~expect:[ status 303; header_contains "location" "error=" ];
      move path "deliver" ~expect:[ status 303; header_contains "location" "done=" ];
      move path "nonsense" ~expect:[ status 303; header_contains "location" "error=Unknown" ];
      (* an unpaid order cancelled: its gear goes back on the shelf *)
      let stove = place_order "ember-stove" in
      get "/gear/ember-stove" ~expect:[ body_contains "Sold out" ];
      move stove "cancel" ~expect:[ status 303; header_contains "location" "done=" ];
      get "/gear/ember-stove" ~expect:[ body_contains "Only 1 left" ];
      Form.mailed [ "was cancelled" ])

let%http "stock and products" =
 fun () ->
  check "restock, add a product, refuse a taken slug" (fun () ->
      sign_in ();
      Form.submit ~endpoint:"admin" "/stock" ~action:"/stock/restock" [ ("slug", "signal-mirror"); ("n", "20") ]
        ~expect:[ status 303; header_contains "location" "done=" ];
      get "/gear/signal-mirror" ~expect:[ body_not_contains "Only " ];
      Form.submit ~endpoint:"admin" "/products/new"
        [ ("slug", "sand-flute"); ("name", "Sand Flute"); ("tagline", "Sings in the wind."); ("description", "A flute.");
          ("price", "19.50"); ("category", "signals"); ("stock", "5") ]
        ~expect:[ status_3xx ];
      get "/gear/sand-flute" ~expect:[ status 200; body_contains "$19.50" ];
      Form.submit ~endpoint:"admin" "/products/new"
        [ ("slug", "ember-stove"); ("name", "Again"); ("tagline", "x"); ("description", "x"); ("price", "1");
          ("category", "fire"); ("stock", "1") ]
        ~expect:[ status 422 ])
