(* End-to-end proof of the server-rendered contact HANDLER against a live server: GET renders the
   page + form (static HTML, no JS bundle); POST reads typed input + validates over the Sift model,
   CSRF-gates the write, and flashes through a redirect (post-redirect-get). Each [check] gets its own
   cookie jar, so the session/CSRF state never bleeds between them. *)
open Fennec_hunt.Http

let find_sub hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then None else if String.sub hay i nn = needle then Some i else go (i + 1) in
  go 0

(* the CSRF hidden field the form embeds (rendered as: name="_csrf_token" value="…") *)
let csrf_token () =
  let b = response_body () in
  let marker = {|name="_csrf_token" value="|} in
  match find_sub b marker with
  | None -> failwith "no _csrf_token in the rendered form"
  | Some i ->
      let start = i + String.length marker in
      let stop = String.index_from b start '"' in
      String.sub b start (stop - start)

let%http "contact handler: server-rendered form, typed POST, CSRF + validation + flash" = fun () ->
  check "GET /contact renders a static HTML page with the form (no JS bundle)" (fun () ->
      get "/contact"
        ~expect:
          [ status 200; is_html; body_contains "Say hello"; body_contains {|name="name"|};
            body_contains {|type="email"|}; body_contains "_csrf_token" ];
      assert (find_sub (response_body ()) "<script" = None));

  check "POST without a CSRF token is rejected (403)" (fun () ->
      post "/contact" ~form:[ ("name", "Sandy"); ("email", "s@dunes.test"); ("message", "hi there") ] ~expect:[ status 403 ]);

  check "a valid POST redirects (PRG) and the flash shows on the next page" (fun () ->
      get "/contact";
      let tok = csrf_token () in
      post "/contact"
        ~form:[ ("name", "Sandy Paws"); ("email", "sandy@dunes.test"); ("message", "Do you ship to the desert?"); ("_csrf_token", tok) ]
        ~follow:true ~expect:[ status 200; body_contains "Thanks, Sandy Paws" ]);

  check "an empty POST re-renders the form with the codec's per-field errors (422)" (fun () ->
      get "/contact";
      let tok = csrf_token () in
      post "/contact" ~form:[ ("name", ""); ("email", ""); ("message", ""); ("_csrf_token", tok) ]
        ~expect:[ status 422; body_contains "must not be empty" ]);

  check "an invalid email is rejected with the HUMAN message, submitted input preserved (422)" (fun () ->
      get "/contact";
      let tok = csrf_token () in
      post "/contact"
        ~form:[ ("name", "Sandy"); ("email", "not-an-email"); ("message", "a long enough message"); ("_csrf_token", tok) ]
        ~expect:[ status 422; body_contains "must be a valid email address"; body_contains {|value="Sandy"|} ]);

  check "no cross-request <head> leak: /contact does not inherit the homepage's OG tags" (fun () ->
      get "/";
      get "/contact" ~expect:[ status 200 ];
      assert (find_sub (response_body ()) "CafeOrCoffeeShop" = None))
