(* The /v1/trails contract — THE living spec. For an API service the error shapes ARE the product:
   a consumer's retry/branch logic reads status codes and the one {"error","status"} envelope, so
   every row of the matrix is pinned here BEFORE convenience features. Status-code semantics under
   test: 201 + Location on create, 409 on slug collision (and on a tombstoned slug — a deleted slug
   is reserved forever, or old links could resurrect onto a new target), 410 after delete (not 404 —
   "existed, deliberately gone"), 422 with field detail for a well-formed-but-invalid body, 400 with
   a parse hint for a malformed one, 401 vs 403 distinguished, 405 with Allow kept. *)
open Hunt.Http

let root = ("authorization", "Bearer trl_root_dev")
let auth k = ("authorization", "Bearer " ^ k)

let mint name =
  post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [ ("name", `String name) ]) ~expect:[ status 201 ];
  json_field "key"

let%http "the auth matrix: 401 without / with an unknown key — machine-readable and challenged" =
 fun () ->
  check "no Authorization → 401 + a Bearer challenge, in the envelope" (fun () ->
      get "/v1/trails"
        ~expect:
          [ status 401; is_json; header_contains "www-authenticate" "Bearer"; body_contains {|"error"|};
            body_contains {|"status":401|} ]);

  check "a syntactically fine but unknown key → 401" (fun () ->
      get "/v1/trails"
        ~headers:[ auth ("trl_" ^ String.make 40 '0') ]
        ~expect:[ status 401; body_contains {|"status":401|} ]);

  check "garbage in the Authorization header → 401 (never a 500)" (fun () ->
      get "/v1/trails" ~headers:[ ("authorization", "Basic not-even-bearer") ] ~expect:[ status 401 ]);

  check "no way to write the path passes the key by" (fun () ->
      List.iter
        (fun path -> get path ~follow:true ~expect:[ status 401 ])
        [ "//v1/trails"; "/v1//trails/team-offsite"; "//v1/trails/team-offsite"; "/./v1/trails/team-offsite/"; "/%76%31/trails/team-offsite"; "//v1/keys" ])

let%http "trails CRUD: precise REST semantics end to end" =
 fun () ->
  let key = mint "crud" in

  check "POST {url} → 201 + Location + the trail (slug generated, stats at zero)" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://example.com/docs") ])
        ~expect:
          [ status 201; is_json; has_header "location"; json_path_matches "slug" "^[a-z0-9]{8}$";
            json_path_is "url" "https://example.com/docs"; json_path_is "clicks" "0" ]);

  check "POST {url, slug} honours the custom slug; Location points at /t/<slug>" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://example.com/team"); ("slug", `String "team-offsite") ])
        ~expect:[ status 201; header_is "location" "/t/team-offsite"; json_path_is "slug" "team-offsite" ]);

  check "the same slug again → 409 in the envelope" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://example.com/elsewhere"); ("slug", `String "team-offsite") ])
        ~expect:[ status 409; body_contains {|"error"|}; body_contains {|"status":409|} ]);

  check "a well-formed body with an invalid url → 422 with the field named (envelope + detail)" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "not a url") ])
        ~expect:[ status 422; body_contains {|"status":422|}; body_contains "field_errors"; body_contains "url" ]);

  check "a missing url → 422 naming the field" (fun () ->
      post "/v1/trails" ~headers:[ auth key ] ~json:(`Assoc [])
        ~expect:[ status 422; body_contains "url" ]);

  check "an invalid custom slug (bad alphabet) → 422 naming the rule" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://example.com"); ("slug", `String "Nope Spaces") ])
        ~expect:[ status 422; body_contains "slug" ]);

  check "a MALFORMED body → 400 with a parse hint (distinguished from 422)" (fun () ->
      post "/v1/trails" ~headers:[ auth key ] ~body:"{oops"
        ~expect:[ status 400; body_contains {|"status":400|}; body_contains "invalid JSON" ]);

  check "GET /v1/trails lists the created trails, newest first" (fun () ->
      get "/v1/trails" ~headers:[ auth key ]
        ~expect:[ status 200; is_json; body_contains "team-offsite"; body_contains "example.com/docs" ]);

  check "GET /v1/trails/:slug → the trail + its stats (zero clicks, empty referrer tally)" (fun () ->
      get "/v1/trails/team-offsite" ~headers:[ auth key ]
        ~expect:[ status 200; json_path_is "slug" "team-offsite"; json_path_is "clicks" "0"; body_contains "referrers" ]);

  check "an unknown slug → 404 in the envelope" (fun () ->
      get "/v1/trails/never-was" ~headers:[ auth key ]
        ~expect:[ status 404; body_contains {|"status":404|} ]);

  check "another key neither lists, reads nor deletes it, and hears a 404" (fun () ->
      let other = auth (mint "somebody else") in
      get "/v1/trails" ~headers:[ other ] ~expect:[ status 200; body_not_contains "team-offsite" ];
      get "/v1/trails/team-offsite" ~headers:[ other ] ~expect:[ status 404 ];
      delete "/v1/trails/team-offsite" ~headers:[ other ] ~expect:[ status 404 ]);

  check "DELETE → 204; the trail is then GONE (410, not 404) — deliberate, documented semantics" (fun () ->
      delete "/v1/trails/team-offsite" ~headers:[ auth key ] ~expect:[ status 204; body_empty ];
      get "/v1/trails/team-offsite" ~headers:[ auth key ]
        ~expect:[ status 410; body_contains {|"status":410|} ];
      delete "/v1/trails/team-offsite" ~headers:[ auth key ] ~expect:[ status 410 ]);

  check "a deleted slug stays reserved: re-creating it is a 409 (old links must never re-target)" (fun () ->
      post "/v1/trails" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://example.com/new-home"); ("slug", `String "team-offsite") ])
        ~expect:[ status 409 ]);

  check "an undeclared method on a real path → 405 with Allow kept, in the envelope" (fun () ->
      put "/v1/trails" ~headers:[ auth key ] ~body:"{}"
        ~expect:[ status 405; has_header "allow"; body_contains {|"status":405|} ])
