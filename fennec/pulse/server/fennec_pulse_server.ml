(* DDP-over-WebSocket server wiring. [Make (R)] over a reactive instance produces the glue that runs
   a DDP session on a live websocket channel: it bridges the session's push [sink] straight to
   [R.run_publication]'s observe deltas (no merge box, no polling), and routes methods through
   [R.call] (translating a reactive [Error] into the DDP error payload). *)

module Rx = Fennec_pulse.Reactive
module Msg = Fennec_ddp.Message
module Session = Fennec_ddp.Session
module Sockjs = Fennec_ddp.Sockjs
module Ws = Paw.Ws_channel
module Accounts = Fennec_accounts.Accounts
module B = Bson

module Make (R : Fennec_pulse.Reactive.REACTIVE) = struct
  let accounts_methods_registered : Accounts.t option ref = ref None
  let built_in : string list ref = ref []

  (* a method that the app has declared itself, [logout] perhaps, is the one that runs *)
  let register_built_in methods =
    let declared = List.filter (fun name -> not (List.mem name !built_in)) (R.method_names ()) in
    let methods = List.filter (fun (name, _) -> not (List.mem name declared)) methods in
    built_in := List.map fst methods;
    R.methods methods

  let register_native_accounts () =
    let accounts = Accounts.current () in
    if not (match !accounts_methods_registered with Some existing -> existing == accounts | None -> false) then begin
        let module Runtime = struct
          type doc = B.t
          type invocation = R.invocation = {
            user_id : string option;
            remote_ip : string option;
            is_simulation : bool;
            login_session : string option;
            set_user_id : ?login_session:string -> string option -> unit;
          }

          exception Error = R.Error

          let methods = register_built_in
        end in
        let module Methods = Accounts.Methods (Runtime) in
        Methods.register accounts;
        accounts_methods_registered := Some accounts
    end

  (* a failure where the endpoint logs nothing: it is told all the same *)
  let on_stderr (a : Paw.Access.t) =
    Printf.eprintf "fennec: %d %s %s%s\n%!" a.status a.meth a.path (match a.error with Some error -> ": " ^ error | None -> "")

  (* what the client hears of a method or a publication that refuses: a code and the reason *)
  let refusal = function
    | R.Error { code; reason } | Session.Method_error { code; reason } -> Some (code, reason)
    | e -> Option.map (fun (no : Fennec_fur_handler.Refusal.t) -> (string_of_int no.status, no.why)) (Fennec_fur_handler.Refusal.of_exn e)

  let logged ?(log = on_stderr) ~kind name f =
    let start = Paw.Access.now () in
    try f () with
    | (Stack_overflow | Out_of_memory | Eio.Cancel.Cancelled _) as e -> raise e
    | e ->
      let backtrace = Printexc.get_raw_backtrace () in
      if refusal e = None then begin
        let error = Some (Paw.Access.failure e backtrace) in
        log (Paw.Access.make ~meth:kind ~path:name ~status:500 ~dur_us:(Paw.Access.elapsed_us ~start) ~bytes:0 ~error ())
      end;
      Printexc.raise_with_backtrace e backtrace

  (* Of a failure the client hears "500" and no more; the server's log has the rest, as it has for a request. *)
  let answer ~log ~kind name f =
    try logged ~log ~kind name f
    with e -> ( match refusal e with Some (code, reason) -> raise (Session.Method_error { code; reason }) | None -> raise e)

  (* a publication in the session's sink-fed form, backed by the delta-driven run_publication *)
  let publication_of ~log name : Session.publication =
   fun ctx sink ->
    answer ~log ~kind:"SUB" name @@ fun () ->
    let h =
      let stands_on watch =
        ctx.Session.stands_on (fun ~changed ->
            let { Rx.still; leave } = watch ~changed in
            { Session.still = (fun () -> logged ~log ~kind:"SUB" name still); leave })
      in
      R.run_publication ~stands_on name ~user_id:ctx.Session.user_id ~params:ctx.Session.params ~on:(function
        | Rx.Added { collection; id; fields } -> sink.Session.added ~collection ~id ~fields
        | Rx.Changed { collection; id; fields; cleared } ->
            sink.Session.changed ~collection ~id ~fields ~cleared
        | Rx.Removed { collection; id } -> sink.Session.removed ~collection ~id)
    in
    (* observe_changes replayed existing docs as [added] during run_publication; signal ready now *)
    sink.Session.ready ();
    { Session.stop = h.Rx.stop }

  (* ---- seeded id minting (latency compensation) ------------------------------------------------
     The client's randomSeed must drive the handler's insert ids so they CONVERGE with its stub's.
     The seam is fiber-local (Eio's equivalent of AsyncLocalStorage): [with_seed] binds the call's
     per-collection streams for the handler's dynamic extent — concurrent methods on other fibers and
     domains each see their own. Outside an Eio run (unit tests) the fiber effect is unhandled, so a
     plain global stands in (single-fiber there — the DD7 pattern). *)

  type _seed_streams = string * (string, int -> int) Hashtbl.t (* seed + per-collection streams *)

  let _seed_key : _seed_streams Eio.Fiber.key = Eio.Fiber.create_key ()
  let _seed_fallback : _seed_streams option ref = ref None

  let _current_streams () =
    match (try Eio.Fiber.get _seed_key with Stdlib.Effect.Unhandled _ -> None) with
    | Some v -> Some v
    | None -> !_seed_fallback

  let () =
    R.set_seeded_id_provider (fun coll ->
        match _current_streams () with
        | None -> None
        | Some (seed, tbl) ->
            Some
              (match Hashtbl.find_opt tbl coll with
              | Some r -> r
              | None ->
                  let r = Method.Seed.stream ~seed ~scope:coll in
                  Hashtbl.replace tbl coll r;
                  r))

  let with_seed seed f =
    let v = (seed, Hashtbl.create 4) in
    (* probe whether a fiber context exists BEFORE running f, so f executes exactly once *)
    match try `Fiber (ignore (Eio.Fiber.get _seed_key : _seed_streams option)) with Stdlib.Effect.Unhandled _ -> `Plain with
    | `Fiber () -> Eio.Fiber.with_binding _seed_key v f
    | `Plain ->
        _seed_fallback := Some v;
        Fun.protect f ~finally:(fun () -> _seed_fallback := None)

  (* a method. The session's per-call context threads through: the connection's user reaches the
     handler's invocation, a login method's set_user_id rebinds the connection, and a randomSeed
     binds the seeded id streams for the handler's extent. *)
  let method_of ~log name : Session.method_fn =
   fun ctx params ->
    let run () =
      answer ~log ~kind:"CALL" name @@ fun () ->
      R.apply ~user_id:ctx.Session.user_id ~remote_ip:ctx.Session.remote_ip ~login_session:ctx.Session.login_session
        ~set_user_id:ctx.Session.set_user_id name params
    in
    match ctx.Session.random_seed with
    | Some (Bson.String seed) when seed <> "" -> with_seed seed run
    | _ -> run ()

  (* the publication/method registries for a session — the names are fixed at registration time *)
  (* a per-session snapshot of the publication/method names (wrapped into session sinks). Rebuilt per
     connection — cheap (O(pubs+methods), all reads of the global tables) and CORRECT even if
     publications are registered after the first session connects; memoizing it would capture a stale
     snapshot and silently miss later registrations. The session's own mutable state is just its subs. *)
  let registries ~log =
    register_native_accounts ();
    let pubs = Hashtbl.create 16 and methods = Hashtbl.create 16 in
    List.iter (fun n -> Hashtbl.replace pubs n (publication_of ~log n)) (R.publications ());
    List.iter (fun n -> Hashtbl.replace methods n (method_of ~log n)) (R.method_names ());
    (pubs, methods)

  (* A connection ends with the login session that it stands on: somebody was signed out, has a new password, or their account is closed.
     The browser comes back as whoever it is by then. *)
  let may_stay session () =
    (match (Session.user_id session, Session.login_session session) with
     | Some user_id, Some session_id -> Accounts.session_lives (Accounts.current ()) ~user_id ~session_id
     | _ -> true)
    (* somebody may see more by now, or less: what they have subscribed to is put right *)
    && Session.look_again session

  let new_session ?user_id ?login_session ?remote_ip ?(log = on_stderr) ?wake ~session_id ~emit () =
    let pubs, methods = registries ~log in
    let unknown kind name =
      let meth = match kind with `Sub -> "SUB" | `Method -> "CALL" in
      log (Paw.Access.make ~meth ~path:name ~status:404 ~dur_us:0 ~bytes:0 ())
    in
    (* the write fence: a method's [updated] is emitted only after R.fence reports every committed
       delta delivered — the client may then safely reveal server truth over its simulation *)
    Session.create ?user_id ?login_session ?remote_ip ~fence:R.fence ~unknown ?wake ~session_id ~emit ~pubs ~methods ()

  let gen_session_id = function Some s -> s | None -> R.ObjectID.make ()

  (* raw /websocket: exactly one DDP JSON message per text frame *)
  let serve ?user_id ?login_session ?remote_ip ?log ?session_id (ch : Ws.t) : unit =
    let session =
      new_session ?user_id ?login_session ?remote_ip ?log ~wake:ch.Ws.look ~session_id:(gen_session_id session_id) ~emit:(fun m -> ch.Ws.send (Msg.encode m)) ()
    in
    (* the DECODE is broadly guarded — a malformed frame is dropped, the connection kept. DISPATCH is
       NOT guarded here: it already handles app-level failures internally (a method exception → a 500
       Result, a failing publication → Nosub), so anything that still escapes it is a genuine
       transport/logic bug and should surface (close the connection) rather than vanish silently. *)
    ch.Ws.on_text <- (fun raw -> match (try Some (Msg.decode raw) with _ -> None) with None -> () | Some m -> Session.dispatch session m);
    ch.Ws.may_stay <- may_stay session;
    ch.Ws.on_close <- (fun () -> Session.close session)

  (* /sockjs: DDP messages are wrapped in SockJS array frames (for the stock Meteor browser client) *)
  let serve_sockjs ?user_id ?login_session ?remote_ip ?log ?session_id (ch : Ws.t) : unit =
    let session =
      new_session ?user_id ?login_session ?remote_ip ?log ~wake:ch.Ws.look ~session_id:(gen_session_id session_id) ~emit:(fun m -> ch.Ws.send (Sockjs.wrap [ Msg.encode m ])) ()
    in
    ch.Ws.send Sockjs.open_frame;
    ch.Ws.on_text <-
      (fun frame ->
        List.iter
          (fun raw -> match (try Some (Msg.decode raw) with _ -> None) with None -> () | Some m -> Session.dispatch session m)
          (Sockjs.unwrap frame));
    ch.Ws.may_stay <- may_stay session;
    ch.Ws.on_close <- (fun () -> Session.close session)

  let paw ?(path = "/websocket") ?origins ?user_id () =
    (* what is wrong with the path or the origins is said here, at the start *)
    let (_ : Paw.t) = Paw.Websocket.make ?origins path ignore in
    fun c ->
     if Paw.Conn.path c <> path then c
     else
      let user_id, login_session = match user_id with Some f -> (f c, None) | None -> Accounts.connects_as (Accounts.current ()) c in
      (* the socket peer IP rides the whole connection into every method_ctx, so the Accounts auth
         methods can rate-limit by client IP (the WS upgrade is the only place we still hold the Conn) *)
      let remote_ip = Paw.Conn.remote_ip c in
      (* a failure goes where the endpoint logs its requests *)
      let log = Paw.Conn.access_sink c in
      let talk ch = serve ?user_id ?login_session ?remote_ip ?log ch in
      (* what a method says to a page is in the language of that page, which it names when it connects *)
      let talk =
        match Fennec_translations.all () with
        | [ _ ] -> talk
        | _ ->
          let lang = Fennec_translations.of_conn c in
          fun ch ->
            talk ch;
            let hears = ch.Ws.on_text in
            ch.Ws.on_text <- (fun raw -> Fennec_translations.during lang (fun () -> hears raw))
      in
      Paw.Websocket.make ?origins path talk c
end

(* The tests speak to the whole of it as a browser would: they hand [serve] a channel whose ends they hold, put frames in on one
   side and read what comes back on the other. *)
module%fixture R = Fennec_pulse.Reactive.Mini
module%fixture D = Make (R)
module%fixture C = R.Collection

let%fixture fake_channel () =
  let out = ref [] in
  let ch = Ws.make (fun s -> out := s :: !out) in
  (ch, out)

let%fixture emitted out = List.rev_map Msg.decode !out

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
  let module R = Fennec_pulse.Reactive.Make (Burrow_core.Memory) in
  let module D = Make (R) in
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
