(* Trails — the API-service archetype: a link shortener + click stats with NO web UI at all (see
   CONCEPT.md). The consumer is curl, a script, or another program; the surface is versioned JSON
   under /v1 plus the redirect itself (/t/:slug — the product). This file IS the whole service:
   the endpoint, its paws, and the routes.

   `fennec dev` discovers this file because it calls Fennec.serve. *)

module Conn = Paw.Conn
module Respond = Fennec.Fur.Respond
module Action = Fennec.Fur.Action
module Pulse = Fennec_pulse_app
module Outbox = Fennec_pulse_workflow.Outbox
module Bson_json = Fennec_mongo_bson_json.Bson_json

(* the facade's module-init wires the ambient data backend behind Trail.create/where/… — but ONLY
   when the module is actually linked, and this service references none of its values (no DDP, no
   publications). install () makes the reference real. *)
let () = Pulse.install ()

(* ── the one error envelope ─────────────────────────────────────────────────────────────────────
   Identical in shape to the framework funnel ({"error","status"}), so a consumer branches on ONE
   format no matter who produced the error — a route, a guard, or the framework itself. *)

let err ?(headers = []) ~status msg (c : Conn.t) : Conn.t =
  let c = List.fold_left (fun c (k, v) -> Paw.set_header k v c) c headers in
  Respond.bson ~status c (Bson.doc [ ("error", Bson.str msg); ("status", Bson.int status) ])

(* a well-formed body that fails validation: 422, the same envelope, plus the canonical per-field
   detail (Respond.error_envelope — the zod-flatten shape) merged in *)
let invalid errs (c : Conn.t) : Conn.t =
  let detail = match Respond.error_envelope errs with Bson.Document fields -> fields | _ -> [] in
  Respond.bson ~status:422 c (Bson.doc (("error", Bson.str "validation failed") :: ("status", Bson.int 422) :: detail))

(* decode a JSON body through a wire codec, splitting the two client mistakes the CONCEPT insists
   stay distinguishable: a MALFORMED body (400 + a parse hint) vs a well-formed-but-invalid one
   (422 + field detail). [k] runs on the decoded value. *)
let with_json codec ~hint (c : Conn.t) k =
  match Action.json codec c with
  | Error [ e ] when e.Sift.code = "json" -> err ~status:400 ("invalid JSON body — " ^ hint) c
  | Error errs -> invalid errs c
  | Ok v -> k v

(* ── auth: the api-key paw ──────────────────────────────────────────────────────────────────────
   Reads [Authorization: Bearer trl_…], resolves it to a live key record (one indexed point-read on
   the digest, constant-time re-check inside Api_key.authenticate), and assigns the record onto the
   conn for handlers/limits downstream. 401 = no usable credential (with a challenge); 403 = a REAL
   key that has been revoked — the caller should stop retrying, not re-authenticate. *)

let current_key : Api_key.t Paw.Assigns.key = Paw.Assigns.key "api_key"

let bearer (c : Conn.t) : string option =
  match Paw.header c "authorization" with
  | Some v when String.length v >= 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
    Some (String.trim (String.sub v 7 (String.length v - 7)))
  | _ -> None

let challenge = ("www-authenticate", {|Bearer realm="trails"|})

let require_key (c : Conn.t) : Conn.t =
  match bearer c with
  | None -> err ~status:401 ~headers:[ challenge ] "missing bearer token" c
  | Some tok -> (
    match Api_key.authenticate tok with
    | None -> err ~status:401 ~headers:[ challenge ] "unknown API key" c
    | Some k when k.Api_key.revoked -> err ~status:403 "API key revoked" c
    | Some k -> Conn.assign c current_key k)

(* everything under /v1/ needs a key, EXCEPT the key-management surface (its own root token below)
   and the /v1 self-description; /healthz and /t/:slug stay public by design. *)
let vault : Paw.t =
 fun c ->
  let p = Conn.path c in
  if String.starts_with ~prefix:"/v1/" p && not (String.starts_with ~prefix:"/v1/keys" p) then require_key c else c

(* ── key management: mint/list/revoke, guarded by the ROOT token ────────────────────────────────
   The root token comes from the environment (TRAILS_ROOT_TOKEN); a dev build defaults it so the
   flow works out of the box, an unset prod build FAILS CLOSED (no possible authorized caller). *)

let root_token =
  match Sys.getenv_opt "TRAILS_ROOT_TOKEN" with
  | Some t when t <> "" -> Some t
  | _ -> if Paw.Dev_proto.is_dev () then Some "trl_root_dev" else None

let require_root (c : Conn.t) : Conn.t =
  match (root_token, bearer c) with
  (* compare digests, not tokens: eqaf equality + no length oracle *)
  | Some rt, Some t when Digestif.SHA256.(equal (digest_string t) (digest_string rt)) -> c
  | _ -> err ~status:401 ~headers:[ ("www-authenticate", {|Bearer realm="trails-root"|}) ] "root token required" c

let root_gate : Paw.t = fun c -> if String.starts_with ~prefix:"/v1/keys" (Conn.path c) then require_root c else c

let key_json (k : Api_key.t) : Bson.t =
  (* the listing view: identify by prefix — the hash never leaves the store, the key was shown once *)
  Bson.doc
    [ ("id", Bson.str k.Api_key.id); ("name", Bson.str k.name); ("prefix", Bson.str k.prefix);
      ("created_at", Bson.str k.created_at); ("revoked", Bson.bool k.revoked) ]

let mint_key c =
  with_json Key_new.codec ~hint:{|send {"name": "who this key is for"}|} c @@ fun (d : Key_new.t) ->
  let key, k = Api_key.register ~name:d.Key_new.name in
  (* the ONE response that ever carries the full key *)
  Respond.bson ~status:201 c
    (Bson.doc
       [ ("key", Bson.str key); ("id", Bson.str k.Api_key.id); ("name", Bson.str k.name);
         ("prefix", Bson.str k.prefix); ("created_at", Bson.str k.created_at) ])

let list_keys c =
  let ks = Api_key.all () |> List.sort (fun (a : Api_key.t) b -> compare b.Api_key.created_at a.Api_key.created_at) in
  Respond.bson c (Bson.doc [ ("keys", Bson.Array (List.map key_json ks)) ])

let revoke_key c =
  let id = Option.value (Paw.param c "id") ~default:"" in
  match List.find_opt (fun (k : Api_key.t) -> k.Api_key.id = id) (Api_key.all ()) with
  | None -> err ~status:404 "no such key" c
  | Some k ->
    ignore (Api_key.save { k with revoked = true });
    Paw.text ~status:204 "" c

(* ── trails CRUD ────────────────────────────────────────────────────────────────────────────────
   The API view is an EXPLICIT wire contract (never the storage shape): no _id, no tombstone flag —
   what a consumer sees is exactly what these functions say. *)

let trail_json (t : Trail.t) : Bson.t =
  Bson.doc
    [ ("slug", Bson.str t.Trail.slug); ("url", Bson.str t.url); ("short", Bson.str ("/t/" ^ t.slug));
      ("created_at", Bson.str t.created_at); ("clicks", Bson.int t.clicks); ("last_click", Bson.str t.last_click) ]

(* one slug, three fates: live / tombstoned (410 forever) / never existed (404). [%q] resolves the
   typed Fields through the local open — the multi-collection call-site idiom. *)
let by_slug slug =
  match Trail.(where [%q slug = slug]) with
  | (t : Trail.t) :: _ -> if t.Trail.deleted then `Gone else `Live t
  | [] -> `Missing

let create_trail c =
  with_json Trail_new.codec ~hint:{|send {"url": "https://…", "slug"?: "custom-slug"}|} c
  @@ fun (d : Trail_new.t) ->
  let slug = match d.Trail_new.slug with Some s -> s | None -> Trail.gen_slug () in
  if not (Trail.valid_slug slug) then invalid [ Sift.err ~code:"slug" [ "slug" ] "must be 1..64 chars of [a-z0-9-]" ] c
  else
    match by_slug slug with
    | `Live _ | `Gone -> err ~status:409 "slug already taken" c (* a tombstoned slug stays reserved *)
    | `Missing ->
      let owner = (Conn.get_exn c current_key).Api_key.id (* the vault guaranteed it *) in
      let t =
        Trail.create
          { Trail.id = ""; slug; url = d.Trail_new.url; key_id = owner; created_at = Stamp.now (); clicks = 0;
            last_click = ""; deleted = false }
      in
      let c = Paw.set_header "location" ("/t/" ^ t.Trail.slug) c in
      Respond.bson ~status:201 c (trail_json t)

let list_trails c =
  let ts =
    Trail.all ()
    |> List.filter (fun (t : Trail.t) -> not t.Trail.deleted)
    |> List.sort (fun (a : Trail.t) b -> compare b.Trail.created_at a.Trail.created_at)
  in
  Respond.bson c (Bson.doc [ ("trails", Bson.Array (List.map trail_json ts)) ])

(* the per-trail stats: the denormalized counters plus the referrer tally grouped from the raw
   clicks at read time (nothing to drift). Tallied by the referring HOST ("direct" = no Referer) —
   full URLs would fragment the report into one row per ?id. *)
let referrer_tally slug =
  Click.(where [%q slug = slug])
  |> List.fold_left
       (fun acc (cl : Click.t) ->
         let r = match Click.host_of_referrer cl.Click.referrer with "" -> "direct" | h -> h in
         (r, 1 + Option.value (List.assoc_opt r acc) ~default:0) :: List.remove_assoc r acc)
       []

let show_trail c =
  let slug = Option.value (Paw.param c "slug") ~default:"" in
  match by_slug slug with
  | `Missing -> err ~status:404 "no such trail" c
  | `Gone -> err ~status:410 "trail deleted" c
  | `Live t ->
    let tally = referrer_tally slug |> List.map (fun (r, n) -> (r, Bson.int n)) in
    let base = match trail_json t with Bson.Document fields -> fields | _ -> [] in
    Respond.bson c (Bson.doc (base @ [ ("referrers", Bson.doc tally) ]))

let delete_trail c =
  let slug = Option.value (Paw.param c "slug") ~default:"" in
  match by_slug slug with
  | `Missing -> err ~status:404 "no such trail" c
  | `Gone -> err ~status:410 "trail deleted" c
  | `Live t ->
    ignore (Trail.save { t with deleted = true });
    Paw.text ~status:204 "" c

(* ── the redirect + its click effect (THE product, and THE hot path) ────────────────────────────
   The click is an ANALYTICS EFFECT in the core layer's sense — fire-and-forget, must never delay
   the response — so it rides the effects outbox: the redirect ENQUEUES (one local insert) and the
   outbox's resident worker, off the request path, RECORDS. At-least-once delivery × an idempotent
   handler (the intent id IS the click's _id: a replay finds it and stops) = the exactly-once
   effect the outbox contract promises. *)

let () =
  Outbox.register ~kind:"click" (fun ~id payload ->
      let g k = Option.value (Bson.get_string payload k) ~default:"" in
      let slug = g "slug" in
      match Click.(where [%q id = id]) with
      | _ :: _ -> () (* a redelivery — the click is already recorded, the counter already moved *)
      | [] ->
        ignore (Click.create { Click.id; slug; referrer = g "referrer"; at = g "at" });
        (match Trail.(where [%q slug = slug]) with
        | (t : Trail.t) :: _ when not t.Trail.deleted ->
          let t = { t with Trail.clicks = t.Trail.clicks + 1; last_click = g "at" } in
          ignore (Trail.save t);
          (* the click event fans out to the owner's registered webhooks — every Nth click each.
             [emit] only ENQUEUES (a further intent); the deliverer signs + POSTs on later ticks. *)
          let key_id = t.Trail.key_id in
          Hook.(where [%q key_id = key_id])
          |> List.iter (fun (h : Hook.t) ->
                 if h.Hook.every_n > 0 && t.Trail.clicks mod h.Hook.every_n = 0 then
                   Webhooks.emit ~hook:h ~body:(Webhooks.event_body ~trail:t ~referrer:(g "referrer") ~at:(g "at")))
        | _ -> () (* deleted mid-flight: keep the raw click, skip the counter *)))

(* one indexed point-read decides; the enqueue is one local insert — the 301 never waits on stats.
   301 (not 302) on purpose: the mapping is permanent, clients may cache the hop — which is exactly
   why a tombstoned slug answers 410 and can never be re-targeted. *)
let follow_trail c =
  let slug = Option.value (Paw.param c "slug") ~default:"" in
  match by_slug slug with
  | `Missing -> err ~status:404 "no such trail" c
  | `Gone -> err ~status:410 "trail deleted" c
  | `Live t ->
    Outbox.enqueue ~kind:"click"
      ~payload:
        (Bson.doc
           [ ("slug", Bson.str slug); ("referrer", Bson.str (Option.value (Paw.header c "referer") ~default:""));
             ("at", Bson.str (Stamp.now ())) ]);
    Paw.redirect ~status:301 t.Trail.url c

(* ── webhooks: register / list / remove / test-fire (all under the caller's API key) ────────────
   The registration response is the ONE place the HMAC secret appears in full — the consumer stores
   it and verifies every delivery with the same pair of functions we sign with (Paw.Webhook). *)

let hook_json ?secret (h : Hook.t) : Bson.t =
  Bson.doc
    ([ ("id", Bson.str h.Hook.id); ("url", Bson.str h.url); ("every_n", Bson.int h.every_n);
       ("created_at", Bson.str h.created_at) ]
    @ match secret with Some s -> [ ("secret", Bson.str s) ] | None -> [])

let register_hook c =
  with_json Hook_new.codec ~hint:{|send {"url": "https://…", "every_n"?: 1}|} c @@ fun (d : Hook_new.t) ->
  let every_n = Option.value d.Hook_new.every_n ~default:1 in
  if every_n < 1 then invalid [ Sift.err ~code:"every_n" [ "every_n" ] "must be >= 1" ] c
  else
    let owner = (Conn.get_exn c current_key).Api_key.id in
    let h = Hook.register ~key_id:owner ~url:d.Hook_new.url ~every_n in
    Respond.bson ~status:201 c (hook_json ~secret:h.Hook.secret h)

let list_hooks c =
  let owner = (Conn.get_exn c current_key).Api_key.id in
  let hs = Hook.(where [%q key_id = owner]) in
  (* listings never carry the secret — it was shown once, at registration *)
  Respond.bson c (Bson.doc [ ("webhooks", Bson.Array (List.map (fun h -> hook_json h) hs)) ])

let remove_hook c =
  let owner = (Conn.get_exn c current_key).Api_key.id in
  let id = Option.value (Paw.param c "id") ~default:"" in
  match Hook.(where [%q key_id = owner]) |> List.find_opt (fun (h : Hook.t) -> h.Hook.id = id) with
  | None -> err ~status:404 "no such webhook" c
  | Some h ->
    Hook.delete h;
    Paw.text ~status:204 "" c

(* fire a SAMPLE delivery through the real pipeline (outbox → sign → POST) to every hook of the
   caller's key — the consumer's end-to-end wiring check. 202: queued, not delivered. *)
let test_hooks c =
  let owner = (Conn.get_exn c current_key).Api_key.id in
  let hs = Hook.(where [%q key_id = owner]) in
  let body =
    Bson_json.to_relaxed_string
      (Bson.doc [ ("event", Bson.str "test"); ("message", Bson.str "hello from trails"); ("at", Bson.str (Stamp.now ())) ])
  in
  List.iter (fun (h : Hook.t) -> Webhooks.emit ~hook:h ~body) hs;
  Respond.bson ~status:202 c (Bson.doc [ ("queued", Bson.int (List.length hs)) ])

(* ── rate limits: per-KEY on writes, per-IP on the public redirect ──────────────────────────────
   Both deny in the one JSON envelope (Retry-After kept). The write bucket keys on the API key the
   vault already assigned; the redirect bucket keys on the peer IP (the paw's fail-closed default). *)

let json_deny ra c = err ~status:429 ~headers:[ ("retry-after", string_of_int ra) ] "rate limit exceeded" c

let write_limiter =
  Paw.Rate_limit.make ~capacity:20 ~per_second:10.0 ~deny:json_deny
    ~key:(fun c -> match Conn.get c current_key with Some k -> "key:" ^ k.Api_key.id | None -> "anon")
    ()

let limit_writes : Paw.t =
 fun c ->
  match Conn.meth c with
  | Paw.Http.POST | Paw.Http.PUT | Paw.Http.PATCH | Paw.Http.DELETE
    when String.starts_with ~prefix:"/v1/" (Conn.path c) ->
    write_limiter c
  | _ -> c

let redirect_limiter = Paw.Rate_limit.make ~capacity:100 ~per_second:50.0 ~deny:json_deny ()
let limit_redirect : Paw.t = fun c -> if String.starts_with ~prefix:"/t/" (Conn.path c) then redirect_limiter c else c

(* ── GET /v1 — the API documents itself ─────────────────────────────────────────────────────────
   One line per route (method, path, auth, what) — explorable from curl alone, no docs site.
   KEEP IN STEP with the endpoint block below; it is the same list, written for machines. *)

let describe c =
  let r m p auth what =
    Bson.doc [ ("method", Bson.str m); ("path", Bson.str p); ("auth", Bson.str auth); ("what", Bson.str what) ]
  in
  Respond.bson c
    (Bson.doc
       [ ("service", Bson.str "trails"); ("version", Bson.str "v1");
         ( "routes",
           Bson.Array
             [ r "GET" "/v1" "none" "this self-description";
               r "GET" "/healthz" "none" "liveness probe";
               r "POST" "/v1/keys" "root token" "mint an API key (shown once)";
               r "GET" "/v1/keys" "root token" "list keys (prefixes only)";
               r "DELETE" "/v1/keys/:id" "root token" "revoke a key (403 afterwards)";
               r "POST" "/v1/trails" "api key" "shorten {url, slug?} — 201 + Location, 409 on collision";
               r "GET" "/v1/trails" "api key" "list trails, newest first";
               r "GET" "/v1/trails/:slug" "api key" "one trail + click stats + referrer tally";
               r "DELETE" "/v1/trails/:slug" "api key" "tombstone — 410 forever, slug stays reserved";
               r "POST" "/v1/webhooks" "api key" "register a click consumer {url, every_n?} — secret shown once";
               r "GET" "/v1/webhooks" "api key" "list webhooks (secrets redacted)";
               r "DELETE" "/v1/webhooks/:id" "api key" "remove a webhook";
               r "POST" "/v1/webhooks/test" "api key" "fire a sample signed delivery";
               r "GET" "/t/:slug" "none" "THE product: 301 to the target, click recorded async" ] ) ])

(* ── the endpoint ───────────────────────────────────────────────────────────────────────────────── *)

let api =
  Paw.endpoint ~name:"api" ~hosts:[ "*" ] ()
  (* /healthz answers before anything else — probes never touch the app *)
  |> Paw.prepend (Paw.Health.make ())
  |> Paw.pipe [ Paw.Logger.make (); Paw.Body_limit.make ~max_bytes:65_536 (); root_gate; vault; limit_writes; limit_redirect ]
  (* the API documents itself — open, it names routes and leaks no data *)
  |> Paw.get "/v1" describe
  (* key management (root token) *)
  |> Paw.post "/v1/keys" mint_key
  |> Paw.get "/v1/keys" list_keys
  |> Paw.delete "/v1/keys/:id" revoke_key
  (* trails (API key) *)
  |> Paw.post "/v1/trails" create_trail
  |> Paw.get "/v1/trails" list_trails
  |> Paw.get "/v1/trails/:slug" show_trail
  |> Paw.delete "/v1/trails/:slug" delete_trail
  (* webhooks (API key) *)
  |> Paw.post "/v1/webhooks" register_hook
  |> Paw.get "/v1/webhooks" list_hooks
  |> Paw.delete "/v1/webhooks/:id" remove_hook
  |> Paw.post "/v1/webhooks/test" test_hooks
  (* the redirect — the product; public by design *)
  |> Paw.get "/t/:slug" follow_trail

(* ~on_error is the one funnel: EVERY error that escapes a handler — the framework's own 404/405/
   timeout/500 included — answers in the same machine-readable JSON envelope, {"error","status"}
   (the 405 keeps its Allow header). An API never renders an HTML error page.
   ~on_start captures the server's [net] for the webhook deliverer (capture-at-boot, the same seam
   the framework's own Mail/Accounts transports use). *)
let () =
  Fennec.serve ~on_error:Paw.Server.json_on_error
    ~on_start:(fun ~sw:_ ~sleep:_ ~net -> Webhooks.boot ~net)
    [ api ]
