(* The SSR first paint is the signed-in viewer's — and ONLY theirs. A publication's SSR seed runs as the
   user of the request being rendered (Fennec_pulse_app.ssr_viewer, read off the ambient conn the
   identity paw signed in), so a signed-in page paints its own rows on the first frame. That is only safe
   because everything a render seeds is PER RENDER (Fur.Per_render): the native DDP store, the accounts client.
   This drives the real chain end to end — real accounts, real login tokens, the real identity paw, the
   built-in [__currentUser] publication — through two renders INTERLEAVED (ada's still open while bob's
   runs, then ada's read again) and an anonymous one, and asserts nobody ever sees anybody else. Plus: a
   signed-in response is private to its reader (Cache-Control). And however many components of a page subscribe
   to the same documents, in however many passes of its render, the database is asked for them once. *)

module A = Fennec_accounts.Accounts
module Client = Fennec_accounts_client
module H = Paw.Http

let failf fmt = Printf.ksprintf (fun s -> prerr_endline ("ssr viewer FAIL: " ^ s); exit 1) fmt
let ok label = function Ok v -> v | Error _ -> failf "%s returned Error" label

let () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Mirage_crypto_rng_unix.use_default ();
  Unix.putenv "MONGO_URL" ":memory:";
  Unix.putenv "FENNEC_SECRET" "ssr-viewer-secret-0123456789abcdef";
  Fennec_data.open_on sw;
  A.start ~config:A.defaults ();
  A.boot ();
  let a = A.current () in
  let person name =
    let u = ok "create_user" (A.create_user a ~username:name ~email:(name ^ "@viewer.example") ~password:"a-long-passphrase" ()) in
    let _, token = ok "login" (A.login_with_password a (A.By_username name) ~password:"a-long-passphrase") in
    (u.id, A.token_to_string token)
  in
  let ada, ada_token = person "ada" and bob, bob_token = person "bob" in
  (* a request as the browser sends it, through the identity paw Fennec.serve prepends *)
  let conn token =
    let headers = match token with Some t -> [ ("Cookie", "_fennec_login=" ^ t) ] | None -> [] in
    A.native_paw () (Paw.Conn.make (H.make_request ~meth:H.GET ~path:"/" ~headers ()))
  in
  (* one SSR render: its own data context, the conn ambient — exactly what Fur_ssr.handler + Paw.app do *)
  let render c f = Fur.Data.with_context (fun () -> Paw.Conn.with_current c f) in
  let who () =
    ignore (Ddp_client.subscribe (Ddp_client.default ()) ~name:"__currentUser" ());
    ( Fur.peek (Client.current_user_id ()),
      (Fur.peek ((Ddp_client.find [@alert "-deprecated"]) (Ddp_client.default ()) "accounts_users" ()))
      |> List.filter_map (fun d -> Bson.get_string d "_id") )
  in
  let ada_conn = conn (Some ada_token) and bob_conn = conn (Some bob_token) and anon = conn None in
  if A.user_id ada_conn <> Some ada || A.user_id bob_conn <> Some bob then failf "the identity paw didn't sign the requests in";
  (* ada's render, interleaved with bob's: each sees itself, and ada's store never picks up bob *)
  let ada_seen, bob_seen, ada_again =
    render ada_conn (fun () ->
        let first = who () in
        let bob_seen = render bob_conn who in
        (first, bob_seen, who ()))
  in
  if ada_seen <> (Some ada, [ ada ]) then failf "ada's first paint isn't ada's (id %s, docs %s)" (Option.value (fst ada_seen) ~default:"-") (String.concat "," (snd ada_seen));
  if bob_seen <> (Some bob, [ bob ]) then failf "bob's first paint isn't bob's (got %s)" (String.concat "," (snd bob_seen));
  if ada_again <> (Some ada, [ ada ]) then failf "bob's render leaked into ada's";
  (* an anonymous render seeds nobody — not even what an earlier render held *)
  (match render anon who with
   | None, [] -> ()
   | _, ids -> failf "an anonymous render saw users: %s" (String.concat "," ids));
  (* the response a signed-in person gets is theirs alone; an anonymous one says nothing *)
  let cache c = Paw.Headers.get (Paw.Conn.apply_before_send c { H.status = 200; headers = []; body = "" }).headers "cache-control" in
  if cache ada_conn <> Some "private" then failf "a signed-in response isn't Cache-Control: private";
  if cache anon <> None then failf "an anonymous response got a cache directive it didn't ask for";
  (* one page, three components with the same subscription and one with another *)
  let asked = ref 0 in
  Ddp_client.publish ~name:"dens" (fun params -> incr asked; [ ("dens", [ Bson.doc [ ("_id", Bson.str "d1"); ("params", Bson.array params) ] ]) ]);
  let page () =
    let subscribed params = Fur.peek (Ddp_client.subscribe (Ddp_client.default ()) ~name:"dens" ~params ()).ready in
    let ready = List.map subscribed [ []; []; [ Bson.int 1 ]; [] ] in
    (ready, List.length (Fur.peek ((Ddp_client.find [@alert "-deprecated"]) (Ddp_client.default ()) "dens" ())))
  in
  if render anon page <> ([ true; true; true; true ], 1) then failf "a component has not got what another one subscribed to before it";
  if !asked <> 2 then failf "one page has asked %d times for two subscriptions" !asked;
  ignore (render anon page);
  if !asked <> 4 then failf "the next page has not asked anew";
  (* a list of which the page has a part says how many there are *)
  let coats = Def.v "coats" Sift.(seal (record (fun id -> id) |> field (req "_id" string) Fun.id)) in
  List.iter (fun id -> ignore (Fennec_pulse_app.create coats id)) [ "red"; "grey"; "white" ];
  let some_coats = Publication.define "coats" ~params:Sift.a0 and query () = Rows.of_ coats ~limit:2 ~total:true () in
  Fennec_pulse_app.publish some_coats ~access:ignore query;
  let coats_page () =
    let rows = Rows.live some_coats () (query ()) in
    (List.length (Fur.peek rows), Fur.peek (Rows.total some_coats ()), Fur.peek (Rows.total (Publication.define "dens" ~params:Sift.a0) ()))
  in
  if render anon coats_page <> (2, 3, 0) then failf "a page does not know how many there are in all";
  print_endline "ssr viewer: OK (first paint is the viewer's; renders never share; signed-in responses are private)"
