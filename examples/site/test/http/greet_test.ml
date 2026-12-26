(* The /greet HANDLER at the HTTP layer — a standalone .mlx (web/handlers/greet.mlx) mounted
   MANUALLY at /greet and reused at /hi/:name. It is a FULL HTTP handler: the SAME view + payload is
   content-negotiated into a hydrated SPA, a JSON body, or static no-JS HTML — and it stays leak-proof
   (request data + Server_only secrets never cross). *)
open Hunt.Http

let%http "handler /greet: full HTTP handler — SPA / JSON / static; leak-proof; reusable" = fun () ->
  check "default -> hydrated SPA; ONLY the codec payload crosses (leak-proof)" (fun () ->
      get "/greet?name=Ada&leak=TOPSECRET"
        ~expect:
          [ status 200; is_html;
            body_contains "Hello, Ada!"; body_contains "server-computed start = 3";
            body_contains ".counter" (* the styles of its components *); body_contains "/_apps/main/main.css" (* the document of its app *);
            body_contains "__FUR_DATA__"; body_contains "handler:greet";
            body_contains {|\"who\":\"Ada\"|}; body_contains "/_handlers/greet/main.js";
            body_not_contains "TOPSECRET"; body_not_contains "sk-live" ]);

  check "?format=json -> the SAME payload as JSON (content negotiation); no HTML/seed/bundle" (fun () ->
      get "/greet?name=Ada&format=json"
        ~expect:[ status 200; is_json; body_contains {|"who":"Ada"|}; body_contains {|"count"|};
                  body_not_contains "__FUR_DATA__"; body_not_contains "main.js" ]);

  check "?format=html -> the SAME view as plain static HTML, NO JS (no bundle, no seed)" (fun () ->
      get "/greet?name=Ada&format=html"
        ~expect:[ status 200; is_html; body_contains "Hello, Ada!"; body_not_contains "__FUR_DATA__";
                  body_not_contains "_handlers/"; body_contains "data-fur"; body_contains ".counter" ]);

  check "the SAME handler is mounted at a path-param route /hi/:name (reuse + params)" (fun () ->
      get "/hi/Bob" ~expect:[ status 200; is_html; body_contains "Hello, Bob!"; body_contains "/_handlers/greet/main.js" ]);

  check "a button's action runs beside the page: it needs the token, leads on, and a refusal is said on the page it came from" (fun () ->
      post "/greet?do=rename" ~form:[ ("who", "Ada") ] ~expect:[ status 403 ];
      submit "/greet" ~action:"/greet?do=rename" [ ("who", "Ada") ] ~follow:true ~expect:[ status 200; body_contains "Hello, Ada!" ];
      submit "/hi/Bob" ~action:"/hi/Bob?do=rename" [ ("who", "Fennec") ] ~expect:[ status_3xx; header_is "location" "/hi/Bob" ];
      get "/hi/Bob" ~expect:[ status 200; body_contains "Hello, Bob!"; body_contains "One desert fox is enough" ]);

  check "an action that the page does not have is not there" (fun () -> submit "/greet" ~action:"/greet?do=other" [] ~expect:[ status 404 ])
