(* A page with a load, over HTTP: one value as a page that lives in the browser, as JSON and as plain HTML, at two addresses. What the request had and
   what the server knows beside that value stays with the server. *)
open Hunt.Http

let%http "/greet: a page, JSON or plain HTML of one value; nothing else crosses; and a second address" = fun () ->
  check "by itself it is a page that lives in the browser, and only the value crosses" (fun () ->
      get "/greet?name=Ada&leak=TOPSECRET"
        ~expect:
          [ status 200; is_html;
            body_contains "Hello, Ada!"; body_contains "server-computed start = 3";
            body_contains ".counter" (* the styles of its components *); body_contains "/_apps/main/main.css" (* the document of its app *);
            body_contains "__FUR_DATA__"; body_contains "handler:greet";
            body_contains {|\"who\":\"Ada\"|}; body_contains "/_apps/main__greet/main.js";
            body_not_contains "TOPSECRET"; body_not_contains "sk-live" ]);

  check "?format=json gives the value alone" (fun () ->
      get "/greet?name=Ada&format=json"
        ~expect:[ status 200; is_json; body_contains {|"who":"Ada"|}; body_contains {|"count"|};
                  body_not_contains "__FUR_DATA__"; body_not_contains "main.js" ]);

  check "?format=html gives the page without any script" (fun () ->
      get "/greet?name=Ada&format=html"
        ~expect:[ status 200; is_html; body_contains "Hello, Ada!"; body_not_contains "__FUR_DATA__";
                  body_not_contains "main__greet"; body_contains "data-fur"; body_contains ".counter" ]);

  check "the same page answers at /hi/:name" (fun () ->
      get "/hi/Bob" ~expect:[ status 200; is_html; body_contains "Hello, Bob!"; body_contains "/_apps/main__greet/main.js" ]);

  check "a button's action runs beside the page: it needs the token, leads on, and a refusal is said on the page it came from" (fun () ->
      post "/greet?do=rename" ~form:[ ("who", "Ada") ] ~expect:[ status 403 ];
      submit "/greet" ~action:"/greet?do=rename" [ ("who", "Ada") ] ~follow:true ~expect:[ status 200; body_contains "Hello, Ada!" ];
      submit "/hi/Bob" ~action:"/hi/Bob?do=rename" [ ("who", "Fennec") ] ~expect:[ status_3xx; header_is "location" "/hi/Bob" ];
      get "/hi/Bob" ~expect:[ status 200; body_contains "Hello, Bob!"; body_contains "One desert fox is enough" ]);

  check "an action that the page does not have is not there" (fun () -> submit "/greet" ~action:"/greet?do=other" [] ~expect:[ status 404 ])
