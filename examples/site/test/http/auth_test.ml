(* Password sign-in end to end over the accounts batteries ([Accounts.password_login_paw] +
   [Accounts.logout_paw]) against a live server: the app's own login page, a CSRF-gated POST, a wrong
   password bounced back with an error, the signed cookie on success, the personalized /me behind it,
   an open-redirect attempt ignored, and a POST-only sign-out. The demo user alice is seeded at boot. *)
open Fennec_hunt.Http

let find_sub hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then None else if String.sub hay i nn = needle then Some i else go (i + 1) in
  go 0

(* the [_csrf_token] input's value, whatever order the renderer put the attributes in *)
let csrf_token () =
  let b = response_body () in
  match find_sub b {|name="_csrf_token"|} with
  | None -> failwith "no _csrf_token in the page"
  | Some i ->
    let open_ = String.rindex_from b i '<' and close = String.index_from b i '>' in
    let tag = String.sub b open_ (close - open_) in
    (match find_sub tag {|value="|} with
     | None -> failwith "the _csrf_token input has no value"
     | Some j -> let start = j + 7 in String.sub tag start (String.index_from tag start '"' - start))

let sign_in ?(extra = []) ?expect login password =
  get "/login";
  let tok = csrf_token () in
  post "/login" ?expect ~form:([ ("login", login); ("password", password); ("_csrf_token", tok) ] @ extra)

let%http "password sign-in: page, CSRF, wrong password, cookie, /me, sign-out" = fun () ->
  check "the login page is the app's own form, CSRF-tokened" (fun () ->
      get "/login" ~expect:[ status 200; is_html; body_contains {|name="login"|}; body_contains "_csrf_token" ]);

  check "a POST without a CSRF token is rejected" (fun () ->
      post "/login" ~form:[ ("login", "alice"); ("password", "correct-horse") ] ~expect:[ status 403 ]);

  check "a wrong password redirects back to the page, which shows the error" (fun () ->
      sign_in "alice" "nope" ~expect:[ status 302; header_is "location" "/login?error=1" ];
      get "/login?error=1" ~expect:[ status 200; body_contains "Wrong username or password" ]);

  check "the right password sets the login cookie and lands on the personalized /me" (fun () ->
      sign_in "alice" "correct-horse" ~expect:[ status 302; header_is "location" "/me" ];
      get "/me" ~expect:[ status 200; body_contains "Signed in as alice" ]);

  check "an email signs in too; a local next is honoured" (fun () ->
      sign_in ~extra:[ ("next", "/hello") ] "alice@example.com" "correct-horse"
        ~expect:[ status 302; header_is "location" "/hello" ]);

  check "an off-site next is ignored (no open redirect)" (fun () ->
      sign_in ~extra:[ ("next", "//evil.example/x") ] "alice" "correct-horse"
        ~expect:[ status 302; header_is "location" "/me" ]);

  check "sign-out is a POST: it expires the session and /me bounces to /login" (fun () ->
      sign_in "alice" "correct-horse";
      get "/me";
      let tok = csrf_token () in
      post "/logout" ~form:[ ("_csrf_token", tok) ] ~expect:[ status 302; header_is "location" "/" ];
      get "/me" ~expect:[ status 302; header_is "location" "/login" ])
