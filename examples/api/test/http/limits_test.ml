(* Rate limits, pinned with real bursts — per-KEY token bucket on the write surface (capacity 20,
   +10/s) and a generous per-IP bucket on the public redirect (capacity 100, +50/s). Both deny in
   the ONE JSON envelope with Retry-After kept — the header a well-behaved client backs off on.
   Each burst runs until its first 429 (bounded far above capacity): a bucket refills while the burst
   runs, so a fixed count would trip or not depending on how loaded the machine is.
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
      let rec burst i =
        if i > 400 then failwith "400 rapid writes never tripped the 20-token bucket"
        else begin
          post "/v1/trails" ~headers:[ auth key ]
            ~json:(`Assoc [ ("url", `String "https://example.com/burst"); ("slug", `String (Printf.sprintf "burst-%d" i)) ]);
          if response_status () <> 429 then burst (i + 1)
          else if i <= 20 then failwith (Printf.sprintf "write %d was refused — under the 20-token capacity" i)
        end
      in
      burst 1;
      if header_opt "retry-after" = None then failwith "429 without Retry-After";
      if not (Fennec_hunt.Unit.contains (response_body ()) {|"status":429|}) then
        failwith ("429 not in the envelope: " ^ response_body ()));

  check "another key still writes — the bucket is PER KEY, not global" (fun () ->
      let other = mint "bystander" in
      post "/v1/trails" ~headers:[ auth other ]
        ~json:(`Assoc [ ("url", `String "https://example.com/ok") ])
        ~expect:[ status 201 ]);

  check "a redirect burst past its (generous) bucket answers 429 too — per IP" (fun () ->
      (* reuse a slug that certainly exists from the burst above *)
      let rec burst i =
        if i > 2000 then failwith "2000 rapid hops never tripped the 100-token bucket"
        else begin
          get "/t/burst-1";
          if response_status () <> 429 then burst (i + 1)
          else if i <= 100 then failwith (Printf.sprintf "hop %d was refused — under the 100-token capacity" i)
        end
      in
      burst 1;
      if header_opt "retry-after" = None then failwith "429 without Retry-After")
