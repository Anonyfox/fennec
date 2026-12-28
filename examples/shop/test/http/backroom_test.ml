(* The back room (the [admin] endpoint) over a live server: the shopkeeper gate, the order state machine
   driven by its buttons, restocking, and the product editor. The dev boot seeds the
   shopkeeper (server.ml setup) — a local, throwaway test account. *)
open Hunt.Http

let sign_in () =
  submit ~endpoint:"admin" "/login" [ ("login", "shopkeeper"); ("password", "open-sesame") ]
    ~expect:[ status_3xx; header_is "location" "/" ]

(* place a guest order on the storefront; its back-room path *)
let place_order slug =
  Fsc.add_to_pack slug;
  submit "/checkout" (Fsc.buyer "rumi@dunes.example") ~expect:[ status_3xx ];
  header "location"

let move path action ~expect = submit ~endpoint:"admin" path ~action:(path ^ "?do=move&to_=" ^ action) [] ~follow:true ~expect

(* the outcome a move lands back on its order with — the flash's notice, or its alert *)
let said msg = [ status 200; body_contains ({|<p class="notice">|} ^ msg) ]
let refused msg = [ status 200; body_contains ({|<p class="notice bad">|} ^ msg) ]

let%http "the back room is the shopkeeper's" =
 fun () ->
  check "an anonymous visit is sent to sign in" (fun () ->
      get "/" ~endpoint:"admin" ~expect:[ status_3xx; header_contains "location" "/login" ];
      get "/login" ~endpoint:"admin" ~expect:[ status 200; body_contains "Sign in — Back room</title>" ]);
  check "a buyer account is not a shopkeeper" (fun () ->
      submit "/signup" [ ("email", "buyer@dunes.example"); ("password", "buyer-test-pass") ] ~expect:[ status_3xx ];
      submit ~endpoint:"admin" "/login" [ ("login", "buyer@dunes.example"); ("password", "buyer-test-pass") ]
        ~expect:[ status_3xx ];
      (* signed in, but not the shopkeeper: refused outright — never bounced back to the sign-in page *)
      get "/" ~endpoint:"admin" ~expect:[ status 403 ]);
  check "the shopkeeper signs in and sees the board" (fun () ->
      sign_in ();
      get "/" ~endpoint:"admin" ~expect:[ status 200; body_contains "Orders" ])

let%http "an order walks the state machine; illegal moves are refused" =
 fun () ->
  check "paid → shipped → delivered, cancel after shipping refused; cancelling restocks" (fun () ->
      let path = place_order "den-bivvy" in
      sign_in ();
      get path ~endpoint:"admin" ~expect:[ status 200; body_contains "Awaiting payment"; body_contains "Mark paid" ];
      move path "paid" ~expect:(said "Now ");
      move path "ship" ~expect:(said "Now ");
      get path ~expect:[ status 200; body_contains "On its way"; body_contains "Tracking number: DSRT" ];
      Fsc.mailed [ "payment received"; "is on its way"; "DSRT-" ];
      move path "cancel" ~expect:(refused "Not possible from");
      move path "deliver" ~expect:(said "Now ");
      move path "nonsense" ~expect:[ status 404 ];
      (* an unpaid order cancelled: its gear goes back on the shelf *)
      let stove = place_order "ember-stove" in
      get "/gear/ember-stove" ~expect:[ body_contains "Sold out" ];
      move stove "cancel" ~expect:(said "Now ");
      get "/gear/ember-stove" ~expect:[ body_contains "Only 1 left" ];
      Fsc.mailed [ "was cancelled" ])

let%http "stock and products" =
 fun () ->
  check "restock, add a product, refuse a taken slug" (fun () ->
      sign_in ();
      submit ~endpoint:"admin" "/stock" ~action:"?do=restock&slug=signal-mirror" [ ("n", "20") ]
        ~follow:true ~expect:[ status 200; body_contains {|<p class="notice">Signal Mirror: |} ];
      get "/gear/signal-mirror" ~expect:[ body_not_contains "Only " ];
      submit ~endpoint:"admin" "/products/new"
        [ ("slug", "sand-flute"); ("name", "Sand Flute"); ("tagline", "Sings in the wind."); ("description", "A flute.");
          ("price", "19.50"); ("category", "signals"); ("stock", "5") ]
        ~expect:[ status_3xx ];
      get "/gear/sand-flute" ~expect:[ status 200; body_contains "$19.50" ];
      (* the editor opens on the stored product: the price back in dollars, the category selected *)
      get ~endpoint:"admin" "/products/sand-flute"
        ~expect:[ status 200; body_contains {|value="19.50"|}; body_contains {|<option value="signals" selected|}; body_contains {|value="5"|} ];
      submit ~endpoint:"admin" "/products/new"
        [ ("slug", "ember-stove"); ("name", "Again"); ("tagline", "x"); ("description", "x"); ("price", "1");
          ("category", "fire"); ("stock", "1") ]
        ~expect:[ status 422; body_contains "is already taken" ])
