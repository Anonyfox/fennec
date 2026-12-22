(* The product itself: GET /t/:slug — a 301 to the target that records the click WITHOUT waiting on
   stats. The covenant under test: the redirect is one indexed point-read plus one enqueue (the click
   is an ANALYTICS EFFECT riding the outbox — at-least-once + an idempotent handler), so stats are
   EVENTUALLY consistent by design and the hop itself stays flat-fast. 301 (not 302) on purpose:
   clients may cache the mapping — which is also why a deleted slug answers 410 and stays reserved. *)
open Hunt.Http

let root = ("authorization", "Bearer trl_root_dev")
let auth k = ("authorization", "Bearer " ^ k)

let mint name =
  post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [ ("name", `String name) ]) ~expect:[ status 201 ];
  json_field "key"

let%http "the redirect hot path: 301 now, stats eventually, truth for the gone" =
 fun () ->
  let key = mint "redirects" in

  check "an unknown slug is a JSON 404 — machines hit /t/ too" (fun () ->
      get "/t/never-was" ~expect:[ status 404; is_json; body_contains {|"status":404|} ]);

  post "/v1/trails" ~headers:[ auth key ]
    ~json:(`Assoc [ ("url", `String "https://example.com/landing"); ("slug", `String "hot-path") ])
    ~expect:[ status 201 ];
  post "/v1/trails" ~headers:[ auth key ]
    ~json:(`Assoc [ ("url", `String "https://example.com/fast"); ("slug", `String "flat-fast") ])
    ~expect:[ status 201 ];

  check "GET /t/hot-path → 301 + Location (permanent: clients may cache the hop)" (fun () ->
      get "/t/hot-path" ~expect:[ status 301; header_is "location" "https://example.com/landing" ]);

  check "the hop is flat-fast — the click rides the outbox, never the response" (fun () ->
      (* the best of five: a hop that waits is slow every time, a busy machine only now and then *)
      let hop () = get "/t/flat-fast" ~expect:[ status 301 ]; elapsed_ms () in
      let ms = List.fold_left min infinity (List.init 5 (fun _ -> hop ())) in
      if ms > 50.0 then failwith (Printf.sprintf "redirect took %.1fms — the hot path must not wait on stats" ms));

  get "/t/hot-path" ~expect:[ status 301 ];

  check "the clicks land EVENTUALLY (fire-and-forget is eventual BY DESIGN; two hops so far)" (fun () ->
      eventually (fun () ->
          get "/v1/trails/hot-path" ~headers:[ auth key ]
            ~expect:[ status 200; json_path_is "clicks" "2"; body_contains "direct"; body_not_empty ]));

  check "a Referer is tallied under its host page (the referrer report)" (fun () ->
      get "/t/hot-path" ~headers:[ ("referer", "https://news.example.org/item?id=42") ] ~expect:[ status 301 ];
      eventually (fun () ->
          get "/v1/trails/hot-path" ~headers:[ auth key ]
            ~expect:[ status 200; json_path_is "clicks" "3"; body_contains "news.example.org" ]));

  check "a deleted trail's /t/ answers 410 — an old short link tells the truth, never re-targets" (fun () ->
      delete "/v1/trails/hot-path" ~headers:[ auth key ] ~expect:[ status 204 ];
      get "/t/hot-path" ~expect:[ status 410; body_contains {|"status":410|} ])
