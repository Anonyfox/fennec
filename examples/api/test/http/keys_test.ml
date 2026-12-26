(* Key management without a UI — mint/list/revoke over routes, guarded by the ROOT token (env
   TRAILS_ROOT_TOKEN; a dev build defaults it to "trl_root_dev" so this spec runs out of the box; an
   unset prod build fails closed). The HYGIENE is the contract under test: the key is shown exactly
   once at mint, only a digest is ever at rest, listings identify by greppable prefix, and revocation
   (not deletion) ends a key's life — an audit trail, and a 403 distinct from 401. *)
open Hunt.Http

let root = ("authorization", "Bearer trl_root_dev")
let auth k = ("authorization", "Bearer " ^ k)

(* mint a key through the real route and hand back (full key, id) — the spec's only way to get one *)
let mint name =
  post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [ ("name", `String name) ]) ~expect:[ status 201 ];
  (json_field "key", json_field "id")

let%http "key management: root-guarded mint/list/revoke; the key is shown exactly once" =
 fun () ->
  check "minting without the root token is a 401 in the one envelope" (fun () ->
      post "/v1/keys"
        ~json:(`Assoc [ ("name", `String "nope") ])
        ~expect:[ status 401; is_json; body_contains {|"error"|}; body_contains {|"status":401|} ]);

  check "a wrong root token is 401 too (never a hint which part was wrong)" (fun () ->
      post "/v1/keys"
        ~headers:[ ("authorization", "Bearer trl_wrong") ]
        ~json:(`Assoc [ ("name", `String "nope") ])
        ~expect:[ status 401 ]);

  check "mint → 201 with the FULL key (trl_ and 40 characters) — the only time it is ever shown" (fun () ->
      post "/v1/keys" ~headers:[ root ]
        ~json:(`Assoc [ ("name", `String "ci-bot") ])
        ~expect:
          [ status 201; is_json; json_path_matches "key" "^trl_[A-Za-z0-9_-]{40}$"; json_path_is "name" "ci-bot";
            json_path_matches "prefix" "^trl_[A-Za-z0-9_-]{8}$" ]);

  check "a mint without a name is a 422 with the field named" (fun () ->
      post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [])
        ~expect:[ status 422; body_contains {|"status":422|}; body_contains "name" ]);

  check "the listing identifies keys by prefix and NEVER carries a hash or a full key" (fun () ->
      let key, _id = mint "listed" in
      get "/v1/keys" ~headers:[ root ]
        ~expect:
          [ status 200; is_json; body_contains {|"prefix":"trl_|}; body_contains "listed";
            body_not_contains {|"hash"|}; body_not_contains key ]);

  check "revoke → 204; the key then answers 403 (a real key, no longer welcome) and lists as revoked" (fun () ->
      let key, id = mint "to-revoke" in
      (* the fresh key works… *)
      get "/v1/trails" ~headers:[ auth key ] ~expect:[ status 200 ];
      (* …until revoked *)
      delete ("/v1/keys/" ^ id) ~headers:[ root ] ~expect:[ status 204; body_empty ];
      get "/v1/trails" ~headers:[ auth key ] ~expect:[ status 403; body_contains {|"status":403|} ];
      get "/v1/keys" ~headers:[ root ] ~expect:[ status 200; body_contains {|"revoked":true|} ]);

  check "revoking an unknown id is a 404 in the envelope" (fun () ->
      delete "/v1/keys/no-such-id" ~headers:[ root ] ~expect:[ status 404; body_contains {|"status":404|} ])
