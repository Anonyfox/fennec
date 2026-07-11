(* The whole service, through the REAL `fennec dev`: boot → healthz → mint a key → shorten →
   follow the redirect → the stats land (async, via the outbox — so the wait is a condition, never
   a sleep-and-hope). This is the archetype's lifecycle proof: everything the http cut pinned
   per-surface, exercised once end-to-end exactly as a developer runs it. *)

module S = Fennec_hunt.System

let contains = Fennec_hunt.Unit.str_contains

let%system "boot → mint → shorten → redirect → stats: one full round-trip on the dev server" = fun sb ->
  let dev = S.dev sb in
  (* generous: the FIRST `fennec dev` here cold-builds the app under the isolated fastdev profile
     (~40s); warm reruns bind in seconds. The wait is a condition either way, never a sleep. *)
  S.wait_ready dev ~port:4000 ~timeout:180.0 ();

  (* liveness first — the probe path never touches the app *)
  S.check "healthz answers" ((S.request 4000 "/healthz").S.status = 200);

  (* the dev build defaults the root token, so the flow needs no environment ceremony *)
  let mint =
    S.request 4000 "/v1/keys" ~meth:"POST"
      ~headers:[ ("authorization", "Bearer trl_root_dev"); ("content-type", "application/json") ]
      ~body:{|{"name":"system-suite"}|}
  in
  S.check "mint answers 201 with a trl_ key" (mint.S.status = 201 && contains mint.S.body "trl_");
  let key =
    (* pull the key out of {"key":"trl_…"} — 44 chars from after the marker *)
    let marker = {|"key":"|} in
    let rec find i =
      if i + String.length marker > String.length mint.S.body then None
      else if String.sub mint.S.body i (String.length marker) = marker then Some (i + String.length marker)
      else find (i + 1)
    in
    match find 0 with Some i -> String.sub mint.S.body i 44 | None -> ""
  in
  S.check "the minted key has the documented shape" (String.length key = 44 && String.sub key 0 4 = "trl_");

  let auth = ("authorization", "Bearer " ^ key) in
  let created =
    S.request 4000 "/v1/trails" ~meth:"POST"
      ~headers:[ auth; ("content-type", "application/json") ]
      ~body:{|{"url":"https://example.com/system","slug":"sys-round"}|}
  in
  S.check "shorten answers 201 + Location /t/sys-round"
    (created.S.status = 201 && S.header created "location" = Some "/t/sys-round");

  let hop = S.request 4000 "/t/sys-round" in
  S.check "the redirect is a 301 to the target"
    (hop.S.status = 301 && S.header hop "location" = Some "https://example.com/system");

  (* the click rides the outbox (1s ticks) — wait on the CONDITION, bounded *)
  S.wait_until ~timeout:10.0 (fun () ->
      contains (S.request 4000 "/v1/trails/sys-round" ~headers:[ auth ]).S.body {|"clicks":1|});
  S.check "the click landed in the stats (async, via the outbox)" true;

  (* and the self-description names the whole surface *)
  S.check "GET /v1 documents the service" (contains (S.request 4000 "/v1").S.body "/v1/trails")
