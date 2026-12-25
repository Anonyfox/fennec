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
    | Pulse.Forbidden reason -> Some ("403", reason)
    | Pulse.Missing -> Some ("404", "Not found")
    | Pulse.Invalid { reason; _ } -> Some ("422", reason)
    | Sift.Invalid errors -> Some ("422", Sift.errors_to_string errors)
    | _ -> None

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
      R.run_publication name ~user_id:ctx.Session.user_id ~params:ctx.Session.params ~on:(function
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
    match (Session.user_id session, Session.login_session session) with
    | Some user_id, Some session_id -> Accounts.session_lives (Accounts.current ()) ~user_id ~session_id
    | _ -> true

  let new_session ?user_id ?login_session ?remote_ip ?(log = on_stderr) ~session_id ~emit () =
    let pubs, methods = registries ~log in
    let unknown kind name =
      let meth = match kind with `Sub -> "SUB" | `Method -> "CALL" in
      log (Paw.Access.make ~meth ~path:name ~status:404 ~dur_us:0 ~bytes:0 ())
    in
    (* the write fence: a method's [updated] is emitted only after R.fence reports every committed
       delta delivered — the client may then safely reveal server truth over its simulation *)
    Session.create ?user_id ?login_session ?remote_ip ~fence:R.fence ~unknown ~session_id ~emit ~pubs ~methods ()

  let gen_session_id = function Some s -> s | None -> R.ObjectID.make ()

  (* raw /websocket: exactly one DDP JSON message per text frame *)
  let serve ?user_id ?login_session ?remote_ip ?log ?session_id (ch : Ws.t) : unit =
    let session =
      new_session ?user_id ?login_session ?remote_ip ?log ~session_id:(gen_session_id session_id) ~emit:(fun m -> ch.Ws.send (Msg.encode m)) ()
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
      new_session ?user_id ?login_session ?remote_ip ?log ~session_id:(gen_session_id session_id) ~emit:(fun m -> ch.Ws.send (Sockjs.wrap [ Msg.encode m ])) ()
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
      Paw.Websocket.make ?origins path (fun ch -> serve ?user_id ?login_session ?remote_ip ?log ch) c
end
