(* Password sign-in end to end over the accounts batteries ([Accounts.password_login_paw] +
   [Accounts.logout_paw]) against a live server: the app's own login page, a CSRF-gated POST, a wrong
   password bounced back with an error, the signed cookie on success, the personalized /me behind it,
   an open-redirect attempt ignored, and a POST-only sign-out. The demo user alice is seeded at boot. *)
open Hunt.Http

let sign_in ?(page = "/login") ?expect login password = submit page ?expect [ ("login", login); ("password", password) ]

let%http "password sign-in: page, CSRF, wrong password, cookie, /me, sign-out" = fun () ->
  check "the login page is the app's own form, CSRF-tokened" (fun () ->
      get "/login" ~expect:[ status 200; is_html; body_contains {|name="login"|}; body_contains "_csrf_token" ]);

  check "a POST without a CSRF token is rejected" (fun () ->
      post "/login" ~form:[ ("login", "alice"); ("password", "correct-horse") ] ~expect:[ status 403 ]);

  check "a wrong password redirects back to the page, which shows the error" (fun () ->
      sign_in "alice" "nope" ~expect:[ status_3xx; header_is "location" "/login?error=1" ];
      get "/login?error=1" ~expect:[ status 200; body_contains "Wrong username or password" ]);

  check "the right password sets the login cookie and lands on the personalized /me" (fun () ->
      sign_in "alice" "correct-horse" ~expect:[ status_3xx; header_is "location" "/me" ];
      get "/me" ~expect:[ status 200; body_contains "Signed in as alice"; body_contains ".me-sub" (* its own styles *) ]);

  check "an email signs in too; a local next is honoured" (fun () ->
      sign_in ~page:"/login?next=/hello" "alice@example.com" "correct-horse"
        ~expect:[ status_3xx; header_is "location" "/hello" ]);

  check "an off-site next is ignored (no open redirect)" (fun () ->
      sign_in ~page:"/login?next=//evil.example/x" "alice" "correct-horse"
        ~expect:[ status_3xx; header_is "location" "/me" ]);

  check "sign-out is a POST: it expires the session and /me bounces to /login, which leads back" (fun () ->
      sign_in "alice" "correct-horse";
      submit "/me" ~action:"/logout" [] ~expect:[ status_3xx; header_is "location" "/" ];
      get "/me" ~expect:[ status_3xx; header_is "location" "/login?next=%2Fme" ])
