(* A second Http suite — the JSON API + streaming surface. It runs against its OWN dedicated
   isolated instance (own port, own server), concurrently with the other suites: the per-suite
   isolation is exactly what makes that safe and deterministic. No ~url — the harness sets
   HUNT_URL. *)
open Hunt.Http

let%http "site api (http)" = fun () ->
  check "health endpoint: JSON shape + timing" (fun () ->
    get "/api/health" ~expect:[ status 200; is_json; json_path_is "ok" "true"; json_path_is "app" "main"; max_elapsed 500.0 ]);

  check "send_chunked stream reassembles in order" (fun () ->
    get "/api/stream" ~expect:[ status 200; body_contains "chunk-1"; body_contains "chunk-2"; body_contains "chunk-3" ]);

  check "send_file streams the file body" (fun () ->
    get "/api/download" ~expect:[ status 200; body_contains "hello from send_file" ]);

  check "extract + assert a JSON field" (fun () ->
    get "/api/health";
    assert (json_field "app" = "main"));

  (* the TYPED resource endpoint (Data.model's refetch source): /api/site-info serves the SAME bytes
     Sift.encode_json Site_info.codec produced — the typed field shape the client decodes back *)
  check "typed resource endpoint: Sift.encode_json shape over the codec" (fun () ->
    get "/api/site-info"
      ~expect:[ status 200; is_json; json_path_is "name" "Fennec"; json_path_is "stars" "1280" ]);

  (* the data of a component (greeting.mlx) is asked of a page that shows it, as its [refetch] does *)
  check "a page gives the data of its component, alone; no other address has it" (fun () ->
    get "/?fennec-data=greeting"
      ~expect:[ status 200; content_type "text/plain"; header_is "cache-control" "no-store"; body_contains "Hello from the server" ];
    get "/?fennec-data=another" ~expect:[ status 404; content_type "text/plain" ];
    get "/products?fennec-data=greeting" ~expect:[ status 404; content_type "text/plain" ];
    get "/api/greeting" ~expect:[ status 404 ])
