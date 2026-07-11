(* Rate limits, pinned with real bursts — per-KEY token bucket on the write surface (capacity 20,
   +10/s) and a generous per-IP bucket on the public redirect (capacity 100, +50/s). Both deny in
   the ONE JSON envelope with Retry-After kept — the header a well-behaved client backs off on.
   The hammers run in their own suite file (own isolated instance), so the spent buckets can never
   bleed into another suite's checks. *)
open Fennec_hunt.Http

let root = ("authorization", "Bearer trl_root_dev")
let auth k = ("authorization", "Bearer " ^ k)

let mint name =
  post "/v1/keys" ~headers:[ root ] ~json:(`Assoc [ ("name", `String name) ]) ~expect:[ status 201 ];
  json_field "key"

let%http "write and redirect bursts hit the bucket: 429 + Retry-After, in the envelope" =
 fun () ->
  let key = mint "burster" in

  check "a write burst past capacity answers 429 + Retry-After in the JSON envelope" (fun () ->
      let saw_429 = ref false in
      for i = 1 to 30 do
        post "/v1/trails" ~headers:[ auth key ]
          ~json:(`Assoc [ ("url", `String "https://example.com/burst"); ("slug", `String (Printf.sprintf "burst-%d" i)) ]);
        if response_status () = 429 then begin
          saw_429 := true;
          if header_opt "retry-after" = None then failwith "429 without Retry-After";
          if not (Fennec_hunt.Unit.str_contains (response_body ()) {|"status":429|}) then
            failwith ("429 not in the envelope: " ^ response_body ())
        end
      done;
      if not !saw_429 then failwith "30 rapid writes never tripped the 20-token bucket");

  check "another key still writes — the bucket is PER KEY, not global" (fun () ->
      let other = mint "bystander" in
      post "/v1/trails" ~headers:[ auth other ]
        ~json:(`Assoc [ ("url", `String "https://example.com/ok") ])
        ~expect:[ status 201 ]);

  check "a redirect burst past its (generous) bucket answers 429 too — per IP" (fun () ->
      (* reuse a slug that certainly exists from the burst above *)
      let saw_429 = ref false in
      (try
         for _ = 1 to 130 do
           get "/t/burst-1";
           if response_status () = 429 then begin
             saw_429 := true;
             if header_opt "retry-after" = None then failwith "429 without Retry-After";
             raise Exit
           end
         done
       with Exit -> ());
      if not !saw_429 then failwith "130 rapid hops never tripped the 100-token bucket")
