(* DDP server, end to end over a FAKE websocket channel. We construct a [Ws_channel.t] (just the
   send/on_text/on_close callbacks), let [Realtime.Make(R).serve] wire a session onto it, feed it
   encoded DDP frames via [on_text], and assert the frames it emits back via [send] — exercising the
   whole stack (decode → session → glue → reactive observe → encode) without a real socket. *)

module R = Fennec_pulse.Reactive.Mini
module D = Fennec_pulse_server.Make (R)
module Msg = Fennec_ddp.Message
module Ws = Paw.Ws_channel
module C = R.Collection
module B = Bson

let fake_channel () =
  let out = ref [] in
  let ch = { Ws.send = (fun s -> out := s :: !out); flush = ignore; on_text = (fun _ -> ()); on_close = (fun () -> ()); may_stay = (fun () -> true) } in
  (ch, out)

let emitted out = List.rev_map Msg.decode !out

let%test "connect → connected, sub → sub-tagged added + ready (full stack)" =
  let feed = C.create ~name:"feed" (Minimongo.create ()) in
  let _ = C.insert feed (B.doc [ ("n", B.int 1) ]) in
  R.publish "rt_feed" (fun _ -> R.Cursor (R.cursor feed ()));
  let ch, out = fake_channel () in
  D.serve ~session_id:"S1" ch;
  ch.Ws.on_text (Msg.encode (Msg.Connect { session = None; version = "1"; support = [] }));
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "sub1"; name = "rt_feed"; params = []; have = None }));
  let ms = emitted out in
  List.exists (function Msg.Connected { session = "S1" } -> true | _ -> false) ms
  && List.exists (function Msg.Added { sub = Some "sub1"; collection = "feed"; _ } -> true | _ -> false) ms
  && List.exists (function Msg.Ready { subs = [ "sub1" ] } -> true | _ -> false) ms

let%test "a live insert after subscribe pushes a sub-tagged added to the channel" =
  let feed = C.create ~name:"feed2" (Minimongo.create ()) in
  R.publish "rt_feed2" (fun _ -> R.Cursor (R.cursor feed ()));
  let ch, out = fake_channel () in
  D.serve ~session_id:"S2" ch;
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "s2"; name = "rt_feed2"; params = []; have = None }));
  let _ = C.insert feed (B.doc [ ("k", B.int 9) ]) in
  List.exists (function Msg.Added { sub = Some "s2"; collection = "feed2"; _ } -> true | _ -> false) (emitted out)

let%test "method call returns a result over the channel" =
  R.methods [ ("rt_sum", fun _ args -> match args with [ B.Int a; B.Int b ] -> B.Int (a + b) | _ -> B.Null) ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"S3" ch;
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_sum"; params = [ B.int 2; B.int 3 ]; id = "m1"; random_seed = None }));
  List.exists (function Msg.Result { id = "m1"; result = Some (B.Int 5); _ } -> true | _ -> false) (emitted out)

let%test "native currentUser always exists and returns anonymous by default" =
  let ch, out = fake_channel () in
  D.serve ~session_id:"S-current-anon" ch;
  ch.Ws.on_text
    (Msg.encode (Msg.Method { method_ = "currentUser"; params = []; id = "m-current"; random_seed = None }));
  List.exists
    (function
      | Msg.Result { id = "m-current"; result = Some (B.Document _ as doc); _ } ->
        B.get doc "userId" = Some B.Null && B.get doc "user" = Some B.Null
      | _ -> false)
    (emitted out)

let%test "initial user_id reaches the first Pulse method" =
  R.methods [ ("rt_whoami_initial", fun inv _ -> match inv.R.user_id with Some u -> B.str u | None -> B.Null) ];
  let ch, out = fake_channel () in
  D.serve ~user_id:"cookie-user" ~session_id:"S-user" ch;
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_whoami_initial"; params = []; id = "m-user"; random_seed = None }));
  List.exists
    (function Msg.Result { id = "m-user"; result = Some (B.String "cookie-user"); _ } -> true | _ -> false)
    (emitted out)

let%test "a method error reaches the client with its code, not a generic 500" =
  R.methods [ ("rt_boom", fun _ _ -> raise (R.Error { code = "403"; reason = "no" })) ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"S4" ch;
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_boom"; params = []; id = "m2"; random_seed = None }));
  List.exists (function Msg.Result { error = Some e; _ } -> e.Msg.code = "403" | _ -> false) (emitted out)

let%test "a refusal raised in a method reaches the client as its code with the reason" =
  R.methods
    [ ("rt_invalid", fun _ _ -> raise (Fur.Invalid { field = Some "name"; reason = "Give it a name" }));
      ("rt_forbidden", fun _ _ -> raise (Fur.Forbidden "Not yours"));
      (* a collection write the model refused *)
      ("rt_model", fun _ _ -> raise (Sift.Invalid [ Sift.err [ "title" ] "is required" ])) ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"S-refusals" ch;
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_invalid"; params = []; id = "m-inv"; random_seed = None }));
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_forbidden"; params = []; id = "m-forb"; random_seed = None }));
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_model"; params = []; id = "m-model"; random_seed = None }));
  let answered id code reason =
    List.exists
      (function
        | Msg.Result { id = i; error = Some e; _ } -> i = id && e.Msg.code = code && e.Msg.reason = Some reason
        | _ -> false)
      (emitted out)
  in
  answered "m-inv" "422" "Give it a name" && answered "m-forb" "403" "Not yours"
  && answered "m-model" "422" "title: is required"

let%test_unit "a method or a publication that fails is in the server's log; one that refuses is not" =
  R.methods [ ("rt_fails", fun _ _ -> raise Not_found); ("rt_refuses", fun _ _ -> raise (Fur.Forbidden "Not yours")) ];
  R.publish "rt_pub_fails" (fun _ -> raise Not_found);
  R.publish "rt_pub_refuses" (fun _ -> raise (Fur.Forbidden "Members only"));
  let ch, out = fake_channel () and logged = ref [] in
  D.serve ~log:(fun a -> logged := a :: !logged) ~session_id:"S-log" ch;
  List.iter (fun name -> ch.Ws.on_text (Msg.encode (Msg.Method { method_ = name; params = []; id = name; random_seed = None }))) [ "rt_fails"; "rt_refuses" ];
  List.iter (fun name -> ch.Ws.on_text (Msg.encode (Msg.Sub { id = name; name; params = []; have = None }))) [ "rt_pub_fails"; "rt_pub_refuses" ];
  let line (a : Paw.Access.t) = Printf.sprintf "%d %s %s %s" a.status a.meth a.path (Option.value a.error ~default:"") in
  Hunt_unit.check "both failures, with their exception"
    (match List.rev_map line !logged with
     | [ call; sub ] -> String.starts_with ~prefix:"500 CALL rt_fails Not_found" call && String.starts_with ~prefix:"500 SUB rt_pub_fails Not_found" sub
     | _ -> false);
  let told id = List.find_map (function Msg.Nosub { id = i; error = Some e } when i = id -> Some (e.Msg.code, e.reason) | _ -> None) (emitted out) in
  Hunt_unit.check "the client hears why it is refused" (told "rt_pub_refuses" = Some ("403", Some "Members only"));
  Hunt_unit.check "and of a failure only that it is one" (told "rt_pub_fails" = Some ("500", Some "publication rt_pub_fails failed"));
  logged := [];
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "s9"; name = "rt_romos"; params = []; have = None }));
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_renmae"; params = []; id = "m9"; random_seed = None }));
  Hunt_unit.check "a name that nobody has registered is in the log" (List.rev_map line !logged = [ "404 SUB rt_romos "; "404 CALL rt_renmae " ])

let%test "a method of the app runs in the place of a built-in one with its name" =
  let module R = Fennec_pulse.Reactive.Make (Fennec_mongo_backend.Mini) in
  let module D = Fennec_pulse_server.Make (R) in
  R.methods [ ("logout", fun _ _ -> B.str "bye") ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"S-own" ch;
  let call name = ch.Ws.on_text (Msg.encode (Msg.Method { method_ = name; params = []; id = name; random_seed = None })) in
  List.iter call [ "logout"; "currentUser" ];
  let answers = List.filter_map (function Msg.Result { id; result; _ } -> Some (id, result) | _ -> None) (emitted out) in
  List.assoc "logout" answers = Some (B.String "bye") && List.assoc "currentUser" answers <> None

let%test "write fence: a method's data delta reaches the channel BEFORE its updated (the sim-reveal order)" =
  let feed = C.create ~name:"feed_fence" (Minimongo.create ()) in
  R.publish "rt_feed_fence" (fun _ -> R.Cursor (R.cursor feed ()));
  R.methods [ ("rt_add_fence", fun _ _ -> B.str (C.insert feed (B.doc [ ("v", B.int 1) ]))) ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"SF" ch;
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "sf"; name = "rt_feed_fence"; params = []; have = None }));
  ch.Ws.on_text (Msg.encode (Msg.Method { method_ = "rt_add_fence"; params = []; id = "mf"; random_seed = None }));
  let ms = emitted out in
  let idx p =
    let rec go i = function [] -> -1 | x :: tl -> if p x then i else go (i + 1) tl in
    go 0 ms
  in
  let added_i = idx (function Msg.Added { collection = "feed_fence"; _ } -> true | _ -> false) in
  let updated_i = idx (function Msg.Updated { methods = [ "mf" ] } -> true | _ -> false) in
  added_i >= 0 && updated_i >= 0 && added_i < updated_i

let%test "latency compensation: a seeded method mints the SAME insert id the client stub predicts" =
  let feed = C.create ~name:"conv" (Minimongo.create ()) in
  R.publish "rt_conv" (fun _ -> R.Cursor (R.cursor feed ()));
  R.methods [ ("rt_conv_add", fun _ _ -> B.str (C.insert feed (B.doc [ ("t", B.int 1) ]))) ];
  let ch, out = fake_channel () in
  D.serve ~session_id:"SC" ch;
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "sc"; name = "rt_conv"; params = []; have = None }));
  ch.Ws.on_text
    (Msg.encode
       (Msg.Method { method_ = "rt_conv_add"; params = []; id = "mc"; random_seed = Some (B.str "seedX") }));
  (* the client stub would mint from the SAME (seed, collection) stream — both sides converge *)
  let predicted =
    Query.Id.random_id ~rng:(Method.Seed.stream ~seed:"seedX" ~scope:"conv") ()
  in
  List.exists (function Msg.Added { collection = "conv"; id; _ } -> id = predicted | _ -> false) (emitted out)

let%test "delta resync full-stack: a Sub with [have] skips held docs, removes the dead, streams the rest" =
  let feed = C.create ~name:"rsync" (Minimongo.create ()) in
  let id_kept = C.insert feed (B.doc [ ("n", B.int 1) ]) in
  let id_new = C.insert feed (B.doc [ ("n", B.int 2) ]) in
  R.publish "rt_rsync" (fun _ -> R.Cursor (R.cursor feed ()));
  let ch, out = fake_channel () in
  D.serve ~session_id:"SR" ch;
  (* the client holds id_kept (current) and a doc that no longer exists *)
  let have =
    [ ("rsync", [ (id_kept, Fennec_ddp.Doc_hash.fields [ ("n", B.Int 1) ]); ("ghost", "deadhash") ]) ]
  in
  ch.Ws.on_text (Msg.encode (Msg.Sub { id = "sr"; name = "rt_rsync"; params = []; have = Some have }));
  let ms = emitted out in
  (not (List.exists (function Msg.Added { id; _ } -> id = id_kept | _ -> false) ms)) (* skipped *)
  && List.exists (function Msg.Added { id; _ } -> id = id_new | _ -> false) ms (* streamed *)
  && List.exists (function Msg.Removed { id = "ghost"; _ } -> true | _ -> false) ms (* dead → removed *)
  && List.exists (function Msg.Ready { subs = [ "sr" ] } -> true | _ -> false) ms

let%test "sockjs serve opens with 'o' and wraps replies in array frames" =
  R.methods [ ("rt_id", fun _ _ -> B.Int 1) ];
  let ch, out = fake_channel () in
  D.serve_sockjs ~session_id:"S5" ch;
  ch.Ws.on_text (Fennec_ddp.Sockjs.client_frame [ Msg.encode (Msg.Connect { session = None; version = "1"; support = [] }) ]);
  match List.rev !out with
  | first :: _ -> first = Fennec_ddp.Sockjs.open_frame && List.exists (fun f -> Fennec_ddp.Sockjs.is_array_frame f) !out
  | [] -> false

let () = exit (Hunt_unit.run ())
