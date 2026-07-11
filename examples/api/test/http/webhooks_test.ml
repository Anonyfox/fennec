(* Outbound webhooks, end to end and SIGNED — the half of API design most toys skip. The suite runs
   its own HTTP sink (Fennec_hunt.Http.sink) and lets the REAL pipeline deliver into it: register →
   click /t/:slug → the click effect fans out → the outbox worker signs + POSTs. The signature is
   verified here EXACTLY the way a consumer would — HMAC-SHA256 over the raw received body against
   the secret shown once at registration — and the delivery id header is the consumer's idempotency
   key (at-least-once made harmless). *)
open Fennec_hunt.Http

let root = ("authorization", "Bearer trl_root_dev")
let auth k = ("authorization", "Bearer " ^ k)

let mint name =
  post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [ ("name", `String name) ]) ~expect:[ status 201 ];
  json_field "key"

(* what a CONSUMER runs on a delivery: recompute the prefixed HMAC over the raw body *)
let expected_signature ~secret body = "sha256=" ^ Digestif.SHA256.(to_hex (hmac_string ~key:secret body))

let%http "webhook management: register (secret shown once), list (secret redacted), remove" =
 fun () ->
  let key = mint "hooks-mgmt" in

  check "registering needs a key: anonymous → 401" (fun () ->
      post "/v1/webhooks" ~json:(`Assoc [ ("url", `String "https://consumer.example/hook") ]) ~expect:[ status 401 ]);

  check "register → 201 with the HMAC secret (whs_…) — the only time it is shown" (fun () ->
      post "/v1/webhooks" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://consumer.example/hook") ])
        ~expect:
          [ status 201; is_json; json_path_matches "secret" "^whs_[0-9a-f]{40}$"; json_path_is "every_n" "1";
            json_path_is "url" "https://consumer.example/hook" ]);

  check "a bad url → 422; every_n < 1 → 422" (fun () ->
      post "/v1/webhooks" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "not a url") ])
        ~expect:[ status 422; body_contains "url" ];
      post "/v1/webhooks" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://consumer.example/h"); ("every_n", `Int 0) ])
        ~expect:[ status 422; body_contains "every_n" ]);

  check "the listing shows the hooks but NEVER a secret" (fun () ->
      get "/v1/webhooks" ~headers:[ auth key ]
        ~expect:[ status 200; body_contains "consumer.example"; body_not_contains {|"secret"|} ]);

  check "removing an unknown hook → 404; removing a real one → 204" (fun () ->
      delete "/v1/webhooks/no-such-id" ~headers:[ auth key ] ~expect:[ status 404 ];
      post "/v1/webhooks" ~headers:[ auth key ]
        ~json:(`Assoc [ ("url", `String "https://temp.example/h") ])
        ~expect:[ status 201 ];
      let id = json_field "id" in
      delete ("/v1/webhooks/" ^ id) ~headers:[ auth key ] ~expect:[ status 204; body_empty ])

let%http "a click delivers ONE signed event to the registered sink — verifiable by the consumer" =
 fun () ->
  let key = mint "hooks-live" in
  let hits =
    sink (fun ~url ~received ->
        (* register the suite's own receiver as the consumer *)
        post "/v1/webhooks" ~headers:[ auth key ]
          ~json:(`Assoc [ ("url", `String (url ^ "/hook")) ])
          ~expect:[ status 201 ];
        let secret = json_field "secret" in
        (* a trail + one public click — the whole pipeline runs for real from here *)
        post "/v1/trails" ~headers:[ auth key ]
          ~json:(`Assoc [ ("url", `String "https://example.com/wave"); ("slug", `String "hooked") ])
          ~expect:[ status 201 ];
        get "/t/hooked" ~headers:[ ("referer", "https://den.example/") ] ~expect:[ status 301 ];
        (* the delivery rides TWO outbox ticks (click effect → webhook intent → POST) *)
        eventually ~within:10.0 (fun () -> if received () = [] then failwith "no delivery yet");
        (* verify like a consumer: recompute the HMAC over the raw received body *)
        match received () with
        | [ d ] ->
          if d.meth <> "POST" || d.path <> "/hook" then failwith "delivery hit the wrong route";
          let signature = match List.assoc_opt "x-trails-signature" d.headers with Some s -> s | None -> failwith "unsigned delivery" in
          if signature <> expected_signature ~secret d.body then failwith "signature does not verify over the raw body";
          if List.assoc_opt "x-trails-delivery" d.headers = None then failwith "no delivery id (the consumer's idempotency key)";
          if not (Fennec_hunt.Unit.str_contains d.body {|"event":"click"|}) then failwith ("not a click event: " ^ d.body);
          if not (Fennec_hunt.Unit.str_contains d.body {|"slug":"hooked"|}) then failwith "event names the wrong trail"
        | ds -> failwith (Printf.sprintf "expected exactly one delivery, got %d" (List.length ds)))
  in
  check "exactly one delivery arrived, signed and attributable" (fun () ->
      if List.length hits <> 1 then failwith "delivery count changed after the body")

let%http "POST /v1/webhooks/test fires a sample delivery through the real pipeline" =
 fun () ->
  let key = mint "hooks-test" in
  let hits =
    sink (fun ~url ~received ->
        post "/v1/webhooks" ~headers:[ auth key ]
          ~json:(`Assoc [ ("url", `String (url ^ "/probe")) ])
          ~expect:[ status 201 ];
        post "/v1/webhooks/test" ~headers:[ auth key ] ~expect:[ status 202; json_path_is "queued" "1" ];
        eventually ~within:10.0 (fun () -> if received () = [] then failwith "no test delivery yet"))
  in
  check "the sample event arrived at the consumer" (fun () ->
      match hits with
      | [ d ] -> if not (Fennec_hunt.Unit.str_contains d.body {|"event":"test"|}) then failwith "not the sample event"
      | ds -> failwith (Printf.sprintf "expected one test delivery, got %d" (List.length ds)))
