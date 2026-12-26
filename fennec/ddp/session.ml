(* The server-side DDP session — transport-agnostic. It consumes decoded DDP messages and produces
   them via [emit]; the websocket shell just pipes bytes. Extended (sub-tagged) mode: the server is
   stateless per session — each subscription's observe deltas are forwarded TAGGED with the sub id,
   and the client merges (DATAFLOW.md §5b). No per-session document copies, no diffing here.
   Publications and methods are caller-supplied, so this is pure and unit-testable with no socket. *)

module Msg = Message

(* a publication streams into this sink; [collection] is per-doc so one pub can feed several
   collections *)
type sink = {
  added : collection:string -> id:string -> fields:(string * Bson.t) list -> unit;
  changed :
    collection:string -> id:string -> fields:(string * Bson.t) list -> cleared:string list -> unit;
  removed : collection:string -> id:string -> unit;
  ready : unit -> unit;
}

type handle = { stop : unit -> unit }
type ground = { still : unit -> bool; leave : unit -> unit }

type publication_ctx = {
  user_id : string option;
  params : Bson.t list;
  stands_on : (changed:(unit -> unit) -> ground) -> unit;
}

type publication = publication_ctx -> sink -> handle

(* the per-call context a method runs in: the connection's current user (set by a prior method via
   [set_user_id] — e.g. a login method), the client's peer IP (for auth-method rate limiting), and
   the client's randomSeed for deterministic id minting *)
type method_ctx = {
  user_id : string option;
  remote_ip : string option;
  login_session : string option;
  set_user_id : ?login_session:string -> string option -> unit;
  random_seed : Bson.t option;
}

type method_fn = method_ctx -> Bson.t list -> Bson.t

(* a subscription as it runs. One that is refused, or that shows nothing, is kept too if it stands on something: that may change. *)
type running = { handle : handle; ground : ground option; is_due : bool Atomic.t (* the ground has changed *) }

type t = {
  emit : Msg.t -> unit;
  pubs : (string, publication) Hashtbl.t;
  methods : (string, method_fn) Hashtbl.t;
  subs : (string, running) Hashtbl.t; (* by the id that the client has given it *)
  session_id : string;
  remote_ip : string option; (* the peer's IP, when the transport knows it — constant per connection *)
  mutable user_id : string option; (* the connection's authenticated user (None = anonymous) *)
  mutable login_session : string option; (* the Accounts session that they are signed in with, if there is one *)
  (* the write fence: runs [k] once the data deltas already committed have been DELIVERED to this
     session's sink, so [updated] can never overtake the writes it announces (default: immediate) *)
  fence : (unit -> unit) -> unit;
  unknown : [ `Sub | `Method ] -> string -> unit;
  wake : unit -> unit;
  mutable subscribes_again : bool; (* the client does so when it is told to *)
}

let create ?user_id ?login_session ?remote_ip ?(fence = fun k -> k ()) ?(unknown = fun _ _ -> ()) ?(wake = ignore) ~session_id ~emit ~pubs ~methods () =
  { emit; pubs; methods; subs = Hashtbl.create 16; session_id; remote_ip; user_id; login_session; fence; unknown; wake; subscribes_again = false }

let stop running = running.handle.stop (); Option.iter (fun ground -> ground.leave ()) running.ground

let end_ t id =
  match Hashtbl.find_opt t.subs id with
  | Some running -> Hashtbl.remove t.subs id; stop running
  | None -> ()

let look_again t =
  let due = Hashtbl.fold (fun id running all -> if Atomic.exchange running.is_due false then (id, running) :: all else all) t.subs [] in
  let is_other (id, running) =
    match Option.fold ~none:true ~some:(fun ground -> ground.still ()) running.ground with
    | true -> false
    (* the client may have ended it meanwhile, or begun another one with its id *)
    | false -> ( match Hashtbl.find_opt t.subs id with Some now -> now == running | None -> false)
    (* nobody can say now, so it is asked again with the next look *)
    | exception ((Stack_overflow | Out_of_memory) as e) -> raise e
    | exception _ -> Atomic.set running.is_due true; false
  in
  match List.filter is_other due with
  | [] -> true
  | others ->
    List.iter (fun (id, _) -> end_ t id) others;
    if t.subscribes_again then t.emit (Msg.Again { subs = List.sort compare (List.map fst others) });
    t.subscribes_again

let user_id t = t.user_id
let login_session t = t.login_session

(* A method or a publication raises this for an application-level error (a code + reason the client switches on);
   the session maps it to the DDP error payload. Control exceptions are re-raised; any other
   unexpected exception becomes a generic 500. *)
exception Method_error of { code : string; reason : string }

let err code reason = { Msg.code; reason = Some reason; message = None; error_type = "Meteor.Error" }

(* ---- delta resync (v2, Sub.have) ---------------------------------------------------------------
   A resubscribing client declares what it already holds — per collection, (id -> Doc_hash of
   fields) — and this sink wrapper turns the publication's FULL initial replay into a difference:
   an [added] whose fields hash to the client's copy is SKIPPED; a held-but-different doc passes
   through (re-adds are idempotent client-side); and at [ready] every held doc the replay did NOT
   cover gets an explicit [removed] — it left the publication while the client was away. This
   REPLACES the client's quiescence pass for that resubscription (the client must not mark held
   docs tentative when it sent [have]). After [ready] the wrapper is inert. *)
let resync_wrap ~(have : (string * (string * string) list) list) (sink : sink) : sink =
  let held : (string * string, string) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun (coll, ids) -> List.iter (fun (id, h) -> Hashtbl.replace held (coll, id) h) ids) have;
  let replaying = ref true in
  {
    added =
      (fun ~collection ~id ~fields ->
        if !replaying then (
          match Hashtbl.find_opt held (collection, id) with
          | Some h ->
              Hashtbl.remove held (collection, id);
              if h <> Doc_hash.fields fields then sink.added ~collection ~id ~fields
              (* matching hash: the client's copy IS current — skip the bytes *)
          | None -> sink.added ~collection ~id ~fields)
        else sink.added ~collection ~id ~fields);
    changed = sink.changed;
    removed =
      (fun ~collection ~id ->
        if !replaying then Hashtbl.remove held (collection, id);
        sink.removed ~collection ~id);
    ready =
      (fun () ->
        (* anything still held left the publication while the client was away *)
        Hashtbl.iter (fun (collection, id) _ -> sink.removed ~collection ~id) held;
        Hashtbl.reset held;
        replaying := false;
        sink.ready ());
  }

(* ── delta resync (v2): the sink wrapper turns a full replay into a difference ── *)
let%test "resync_wrap: skips matching docs, passes changed/new ones, removes the dead at ready" =
  let out = ref [] in
  let sink =
    { added = (fun ~collection ~id ~fields:_ -> out := ("added", collection, id) :: !out);
      changed = (fun ~collection ~id ~fields:_ ~cleared:_ -> out := ("changed", collection, id) :: !out);
      removed = (fun ~collection ~id -> out := ("removed", collection, id) :: !out);
      ready = (fun () -> out := ("ready", "", "") :: !out) }
  in
  let f_same = [ ("n", Bson.int 1) ] and f_diff = [ ("n", Bson.int 2) ] in
  let have = [ ("c", [ ("same", Doc_hash.fields f_same); ("stale", Doc_hash.fields f_same); ("dead", "x") ]) ] in
  let w = resync_wrap ~have sink in
  w.added ~collection:"c" ~id:"same" ~fields:f_same; (* matching → skipped *)
  w.added ~collection:"c" ~id:"stale" ~fields:f_diff; (* held but different → passes *)
  w.added ~collection:"c" ~id:"new" ~fields:f_same; (* not held → passes *)
  w.ready ();
  w.added ~collection:"c" ~id:"live" ~fields:f_same; (* post-ready → inert passthrough *)
  let ms = List.rev !out in
  ms = [ ("added", "c", "stale"); ("added", "c", "new"); ("removed", "c", "dead"); ("ready", "", "");
         ("added", "c", "live") ]

let dispatch (t : t) (m : Msg.t) : unit =
  match m with
  | Msg.Connect { support; _ } ->
      t.subscribes_again <- List.mem Msg.understands_again support;
      t.emit (Msg.Connected { session = t.session_id });
      t.emit (Msg.User { id = t.user_id })
  | Msg.Ping { id } -> t.emit (Msg.Pong { id })
  | Msg.Pong _ -> ()
  | Msg.Sub { id; name; params; have } -> (
      match Hashtbl.find_opt t.pubs name with
      | None ->
          t.unknown `Sub name;
          t.emit (Msg.Nosub { id; error = Some (err "404" ("no publication " ^ name)) })
      | Some pub ->
          (* a fresh sub with an existing id replaces the old running one *)
          end_ t id;
          let sink =
            {
              added =
                (fun ~collection ~id:docid ~fields ->
                  t.emit (Msg.Added { collection; id = docid; fields; sub = Some id }));
              changed =
                (fun ~collection ~id:docid ~fields ~cleared ->
                  t.emit (Msg.Changed { collection; id = docid; fields; cleared; sub = Some id }));
              removed =
                (fun ~collection ~id:docid ->
                  t.emit (Msg.Removed { collection; id = docid; sub = Some id }));
              ready = (fun () -> t.emit (Msg.Ready { subs = [ id ] }));
            }
          in
          (* v2 delta resync: when the client declared what it already holds, wrap the sink so the
             initial replay skips matching docs and [ready] emits explicit removed for dead ones *)
          let sink = match have with Some have -> resync_wrap ~have sink | None -> sink in
          (* a publication that raises must not hang the client in "loading" (nor unwind the read
             loop) — surface it as a Nosub error, re-raising only the control exceptions *)
          let is_due = Atomic.make false and ground = ref None in
          let stands_on watch = ground := Some (watch ~changed:(fun () -> if not (Atomic.exchange is_due true) then t.wake ())) in
          let started =
            try `Ok (pub { user_id = t.user_id; params; stands_on } sink)
            with
            | Method_error { code; reason } -> `Refused (code, reason)
            | (Stack_overflow | Out_of_memory) as e -> raise e
            | _ -> `Refused ("500", "publication " ^ name ^ " failed")
          in
          match started with
          | `Ok handle -> Hashtbl.replace t.subs id { handle; ground = !ground; is_due }
          | `Refused (code, reason) ->
              if !ground <> None then Hashtbl.replace t.subs id { handle = { stop = ignore }; ground = !ground; is_due };
              t.emit (Msg.Nosub { id; error = Some (err code reason) }))
  | Msg.Unsub { id } ->
      end_ t id;
      t.emit (Msg.Nosub { id; error = None })
  | Msg.Method { id; method_; params; random_seed } -> (
      match Hashtbl.find_opt t.methods method_ with
      | None ->
          t.unknown `Method method_;
          t.emit (Msg.Result { id; error = Some (err "404" ("no method " ^ method_)); result = None });
          t.emit (Msg.Updated { methods = [ id ] })
      | Some f ->
          let ctx =
            { user_id = t.user_id;
              remote_ip = t.remote_ip;
              login_session = t.login_session;
              set_user_id =
                (fun ?login_session u ->
                  if u <> t.user_id || login_session <> None then t.login_session <- login_session;
                  if u <> t.user_id then begin
                    t.user_id <- u;
                    (* what they had was for somebody else; the client subscribes again when it hears who it is now *)
                    if t.subscribes_again then List.iter (end_ t) (List.of_seq (Hashtbl.to_seq_keys t.subs));
                    t.emit (Msg.User { id = u })
                  end);
              random_seed }
          in
          (match
             try Ok (f ctx params) with
             | Method_error { code; reason } -> Error (code, reason)
             | (Stack_overflow | Out_of_memory) as e -> raise e
             | _ -> Error ("500", "method failed")
           with
           | Ok v -> t.emit (Msg.Result { id; error = None; result = Some v })
           | Error (code, reason) ->
               t.emit (Msg.Result { id; error = Some (err code reason); result = None }));
          (* the write fence: [updated] is the client's cue to reveal server truth (drop its
             optimistic simulation), so it must FOLLOW the data deltas this method's writes caused *)
          t.fence (fun () -> t.emit (Msg.Updated { methods = [ id ] })))
  | _ -> ()

(* ── session state machine ── *)
let%test "session: connect emits connected; ping emits pong" =
  let out = ref [] in
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods:(Hashtbl.create 1) () in
  dispatch s (Message.Connect { session = None; version = "1"; support = [] });
  dispatch s (Message.Ping { id = Some "p" });
  (* connect now also pushes the connection identity (v2 fennecUser) — anonymous here *)
  match !out with
  | [ Message.Pong { id = Some "p" }; Message.User { id = None }; Message.Connected { session = "S" } ] -> true
  | _ -> false

let%test "session: sub runs the publication sub-tagged and emits ready" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "feed" (fun _ctx (sink : sink) ->
      sink.added ~collection:"items" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
      sink.ready ();
      { stop = (fun () -> ()) });
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  dispatch s (Message.Sub { id = "sub1"; name = "feed"; params = []; have = None });
  List.exists (function Message.Added a -> a.sub = Some "sub1" && a.collection = "items" | _ -> false) !out
  && List.exists (function Message.Ready { subs = [ "sub1" ] } -> true | _ -> false) !out

let%test "session: method emits result + updated; unknown pub emits nosub" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "sum" (fun _ctx args -> match args with [ Bson.Int a; Bson.Int b ] -> Bson.Int (a + b) | _ -> Bson.Null);
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  dispatch s (Message.Method { method_ = "sum"; params = [ Bson.int 2; Bson.int 3 ]; id = "m1"; random_seed = None });
  dispatch s (Message.Sub { id = "s2"; name = "nope"; params = []; have = None });
  List.exists (function Message.Result { id = "m1"; result = Some (Bson.Int 5); _ } -> true | _ -> false) !out
  && List.exists (function Message.Updated { methods = [ "m1" ] } -> true | _ -> false) !out
  && List.exists (function Message.Nosub { id = "s2"; error = Some _ } -> true | _ -> false) !out

let%test "session: a method's Method_error is reported, not collapsed to 500" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "boom" (fun _ctx _ -> raise (Method_error { code = "403"; reason = "Not authorized" }));
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  dispatch s (Message.Method { method_ = "boom"; params = []; id = "m"; random_seed = None });
  List.exists
    (function
      | Message.Result { error = Some e; _ } -> e.Message.code = "403" && e.Message.reason = Some "Not authorized"
      | _ -> false)
    !out

let%test "session: publication receives the current user_id, including anonymous" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "who" (fun (ctx : publication_ctx) (sink : sink) ->
      sink.added ~collection:"sessions" ~id:"1"
        ~fields:[ ("userId", (match ctx.user_id with Some uid -> Bson.str uid | None -> Bson.Null)) ];
      sink.ready ();
      { stop = (fun () -> ()) });
  let s =
    create ~user_id:"cookie-user" ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs
      ~methods:(Hashtbl.create 1) ()
  in
  dispatch s (Message.Sub { id = "sub1"; name = "who"; params = []; have = None });
  List.exists
    (function
      | Message.Added { fields; _ } -> List.assoc_opt "userId" fields = Some (Bson.String "cookie-user")
      | _ -> false)
    !out
  &&
  let out = ref [] in
  let s = create ~session_id:"S2" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  dispatch s (Message.Sub { id = "sub2"; name = "who"; params = []; have = None });
  List.exists
    (function
      | Message.Added { fields; _ } -> List.assoc_opt "userId" fields = Some Bson.Null
      | _ -> false)
    !out

let%test "session: a throwing publication emits Nosub, not a hang" =
  let out = ref [] in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "boom" (fun _ctx (_ : sink) -> failwith "publication boom");
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  dispatch s (Message.Sub { id = "sub1"; name = "boom"; params = []; have = None });
  List.exists (function Message.Nosub { id = "sub1"; error = Some _ } -> true | _ -> false) !out

let%test "session: set_user_id rebinds the connection's user for subsequent methods" =
  let out = ref [] in
  let methods = Hashtbl.create 2 in
  Hashtbl.replace methods "login" (fun (ctx : method_ctx) _ -> ctx.set_user_id (Some "alice"); Bson.Bool true);
  Hashtbl.replace methods "whoami" (fun (ctx : method_ctx) _ ->
      match ctx.user_id with Some u -> Bson.str u | None -> Bson.Null);
  let s = create ~session_id:"S" ~emit:(fun m -> out := m :: !out) ~pubs:(Hashtbl.create 1) ~methods () in
  dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m1"; random_seed = None });
  dispatch s (Message.Method { method_ = "login"; params = []; id = "m2"; random_seed = None });
  dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m3"; random_seed = None });
  List.exists (function Message.Result { id = "m1"; result = Some Bson.Null; _ } -> true | _ -> false) !out
  && List.exists (function Message.Result { id = "m3"; result = Some (Bson.String "alice"); _ } -> true | _ -> false) !out
  && user_id s = Some "alice"

let%test "session: initial user_id is visible to the first method" =
  let out = ref [] in
  let methods = Hashtbl.create 1 in
  Hashtbl.replace methods "whoami" (fun (ctx : method_ctx) _ ->
      match ctx.user_id with Some u -> Bson.str u | None -> Bson.Null);
  let s =
    create ~user_id:"cookie-user" ~session_id:"S" ~emit:(fun m -> out := m :: !out)
      ~pubs:(Hashtbl.create 1) ~methods ()
  in
  dispatch s (Message.Method { method_ = "whoami"; params = []; id = "m1"; random_seed = None });
  user_id s = Some "cookie-user"
  && List.exists (function Message.Result { id = "m1"; result = Some (Bson.String "cookie-user"); _ } -> true | _ -> false) !out

(* tear down all running subscriptions (connection closed) *)
let close (t : t) = Hashtbl.iter (fun _ running -> stop running) t.subs; Hashtbl.clear t.subs

let%fixture resting ?(support = [ "1"; Msg.understands_again ]) () =
  let out = ref [] and woken = ref 0 and changed = ref ignore and answer = ref (Ok true) and left = ref 0 and stopped = ref 0 in
  let publication (ctx : publication_ctx) (sink : sink) =
    ctx.stands_on (fun ~changed:tell -> changed := tell; { still = (fun () -> Result.fold ~ok:Fun.id ~error:raise !answer); leave = (fun () -> incr left) });
    if ctx.params = [] then sink.ready () else raise (Method_error { code = "403"; reason = "no" });
    { stop = (fun () -> incr stopped) }
  in
  let pubs = Hashtbl.create 1 in
  Hashtbl.replace pubs "herd" publication;
  let s = create ~session_id:"S" ~wake:(fun () -> incr woken) ~emit:(fun m -> out := m :: !out) ~pubs ~methods:(Hashtbl.create 1) () in
  dispatch s (Connect { session = None; version = "1"; support });
  let sub params = dispatch s (Sub { id = "a"; name = "herd"; params; have = None }) in
  let told () = let all = List.rev !out in out := []; all in
  (s, sub, told, woken, (fun () -> !changed ()), answer, left, stopped)

let%test_unit "a subscription whose ground has changed is asked for once, and stopped only if the answer is another one" =
  let s, sub, told, woken, change, answer, left, stopped = resting () in
  sub [];
  ignore (told ());
  change (); change ();
  Hunt_unit.check "woken once, and the same goes on" (!woken = 1 && look_again s && told () = [] && !stopped = 0);
  answer := Error Exit;
  change ();
  Hunt_unit.check "nobody can say: it goes on" (look_again s && told () = [] && !stopped = 0);
  answer := Ok false;
  Hunt_unit.check "and is asked again with the next look" (look_again s && told () = [ Msg.Again { subs = [ "a" ] } ] && !stopped = 1 && !left = 1);
  Hunt_unit.check "then there is nothing more to ask" (look_again s && told () = [])

let%test_unit "one that is refused is told of when it would not be any more, and not once the client has ended it" =
  let s, sub, told, _, change, answer, left, _ = resting () in
  answer := Ok false;
  sub [ Bson.Null ];
  Hunt_unit.check "refused" (List.exists (function Msg.Nosub { error = Some _; _ } -> true | _ -> false) (told ()));
  change ();
  Hunt_unit.check "asked for again" (look_again s && told () = [ Msg.Again { subs = [ "a" ] } ]);
  sub [ Bson.Null ];
  dispatch s (Unsub { id = "a" });
  ignore (told ());
  change ();
  Hunt_unit.check "ended by the client" (look_again s && told () = [] && !left = 2)

let%test "a client that does not subscribe again when told so has to begin anew" =
  let s, sub, told, _, change, answer, _, stopped = resting ~support:[ "1" ] () in
  sub [];
  ignore (told ());
  answer := Ok false;
  change ();
  (not (look_again s)) && told () = [] && !stopped = 1
