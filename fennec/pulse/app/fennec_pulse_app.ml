(* The server data facade. Wraps the Reactive/server/Typed functors over the production Dynamic
   backend (mem-or-mongo, chosen by the global Mongo env) into ONE ambient module. A server file
   does: declare collections' publications/methods → done. No functor aliases, no
   per-collection backend threading, no double-declared SSR publication. *)

module D = Fennec_mongo_dynamic.Dynamic
module R = Fennec_pulse.Reactive.Make (D)
module RT = Fennec_pulse_server.Make (R)
module T = Fennec_pulse.Typed.Make (R)

(* No app-level lifecycle: [Fennec.serve] installs the ambient Eio switch and (for a burrow:// authority)
   opens the mongosh wire endpoint at boot — all from MONGO_URL. Collections resolve via [D.collection]. *)

(* one reactive collection per name (stable mux uid; indexes reconciled once on creation), re-wrapped
   per call as a cheap typed handle *)
let _reactives : (string, R.Collection.t) Hashtbl.t = Hashtbl.create 16

let collection (def : 'a Def.t) : 'a T.t =
  let name = Def.name def in
  let coll =
    match Hashtbl.find_opt _reactives name with
    | Some c -> c
    | None ->
        let c = R.Collection.create ~name (D.collection ~name ()) in
        Hashtbl.replace _reactives name c;
        T.reconcile c (Def.all_indexes def);
        T.install_validator c (Def.validator def);
        c
  in
  T.of_reactive def coll

(* Open every declared collection at boot — creation, index + validator reconcile — so that schema work
   never lands on a first request's path, and never inside a workflow's transaction (where the embedded
   backend cannot create a collection). Runs from the data layer's boot, before the app's on_start. *)
let () =
  Fennec_mongo_dynamic.on_boot (fun () ->
      List.iter (fun (Def.Declared d) -> ignore (collection d)) (Def.declared ()))

(* server writes (used inside method handlers): validating, ambient *)
let insert def v = T.insert (collection def) v

(* Seed-if-empty: insert the bootstrap documents only when the collection currently has none.
   Idempotent across restarts, which is what makes the two database lifecycles both behave correctly
   from the SAME [on_start] call:
   - a DURABLE dev DB (burrow) is seeded ONCE — a later `fennec dev` reboot sees the persisted docs
     (count > 0) and skips, so your edits survive instead of being buried under duplicate seed rows;
   - a FRESH `:memory:` / temp e2e DB is always empty at boot, so every test run re-seeds it for a
     clean, deterministic slate.
   [T.count] reads the backing store synchronously server-side (the server IS the source of truth, not
   an async mirror), so it reflects persisted documents. *)
let seed def vs = if T.count (collection def) () = 0 then List.iter (fun v -> ignore (insert def v)) vs
let update def ?multi ~where m = T.update (collection def) ?multi ~where m
let upsert def ?multi ~where m = T.upsert (collection def) ?multi ~where m
let remove def ~where = T.remove (collection def) ~where

(* ONE publish call: the live DDP publication AND the SSR seed, both keyed by the collection's name.
   [~where] maps the connection's identity ([~user_id], Meteor's [this.userId]) + the subscription
   [params] to typed clauses — so a publication can be AUTHORIZED (return more rows to an authed admin,
   the published-only subset to anonymous). The default publishes the whole collection to everyone.

   Both sides scope by the SAME identity: the LIVE cursor by the connection's [pub.user_id], the SSR
   seed by the signed-in user of the request being rendered ({!ssr_viewer}) — so a signed-in page's
   first paint already holds the rows the socket will deliver, with no empty flash. That HTML is
   personal, so the accounts identity paw marks every signed-in response [Cache-Control: private]: a
   shared cache never stores one person's rows for another. *)
(* who the SSR render is for: the signed-in user of the request being rendered (the identity paw
   {!Fennec.serve} prepends has resolved it onto the ambient conn); [None] outside a request *)
let ssr_viewer () = Option.bind (Paw.Conn.current ()) Fennec_accounts.Accounts.user_id

(* a publication's caller, bound while its window is computed — so [Accounts.me ()] there is the
   socket's user (who may have signed in since the socket opened), not the upgrade request's *)
let _caller_key : string option Eio.Fiber.key = Eio.Fiber.create_key ()
let _as_caller (u : string option) f =
  match Eio.Fiber.with_binding _caller_key u f with v -> v | exception Stdlib.Effect.Unhandled _ -> f ()
let _bound_caller () = try Eio.Fiber.get _caller_key with Stdlib.Effect.Unhandled _ -> None

(* Of two with one name the later one takes the place of the first, and sends what its pages do not expect. But that a name comes
   again is no mistake by itself: a test sets the app up once more, somebody says a publication anew in the console. It is one when a server
   starts with both. *)
let twice : string list Atomic.t = Atomic.make []

let once what names name =
  if List.mem name names then
    let why = Printf.sprintf "there are two %s with the name %S, and only one of them can answer. Give one another name." what name in
    Atomic.set twice (Atomic.get twice @ [ why ])

let mistakes () = Atomic.get twice

(* the one registration: the live publication AND its SSR seed, over the raw wire params *)
let register ~name ~where ?sort ~(limit_of : Bson.t list -> int option) ?fields (def : 'a Def.t) =
  once "publications" (R.publications ()) name;
  let coll = Def.name def and stored = T.collection (collection def) in
  let sort = Option.map Sort.to_bson sort and fields = Option.map Projection.with_id fields in
  let window ~where params = R.Collection.find stored ~selector:(Filter.to_bson (Filter.all where)) ?sort ?limit:(limit_of params) ?fields () in
  R.publish name (fun (pub : R.publication) ->
      (* live, a window the caller may not see is simply empty — hidden reads as absent *)
      let where =
        match _as_caller pub.user_id (fun () -> where ~user_id:pub.user_id pub.params) with
        | w -> w
        | exception Fur.Missing -> [ Filter.none ]
      in
      R.Cursor (window ~where pub.params));
  (* the SSR seed: the same window, grouped under the COLLECTION it fills. The page of one that fails is shown without it, so
     the log of the request has to say so *)
  Ddp_client.publish ~name (fun params ->
      RT.logged ?log:(Option.bind (Paw.Conn.current ()) Paw.Conn.access_sink) ~kind:"SUB" name (fun () ->
          [ (coll, R.Collection.fetch (window ~where:(where ~user_id:(ssr_viewer ()) params) params)) ]))

let publish ?name ?(where = fun ~user_id:_ -> []) ?sort ?limit ?fields (def : 'a Def.t) =
  register ~name:(Option.value name ~default:(Def.name def)) ~where:(fun ~user_id _ -> where ~user_id) ?sort
    ~limit_of:(fun _ -> limit) ?fields def

let publish_with (p : 'p Publication.t) ?(where = fun ~user_id:_ _ -> []) ?sort ?limit ?fields (def : 'a Def.t) =
  let read params =
    match Publication.decode p params with
    | Some v -> v
    | None -> raise (Fur.Invalid { field = None; reason = "These are not the params of " ^ Publication.name p ^ ". Reload the page." })
  in
  register ~name:(Publication.name p) ?sort ?fields def
    ~where:(fun ~user_id params -> where ~user_id (read params))
    ~limit_of:(fun params -> Option.map (fun limit -> limit (read params)) limit)

(* register a typed method handler (the one client write path) *)
let method_ m handler = R.handle m handler

(* ---- the non-web core, re-exported so a server / collections / workflows file opens ONE module ----
   [transaction] runs a block in the transparent transaction (commit on return, roll back on raise);
   [Workflow]/[Schedule] are the reactions runtime the ppx targets. *)
let transaction f = Fennec_mongo_dynamic.Tx.run f

module Workflow = Fennec_pulse_workflow.Workflow
module Schedule = Fennec_pulse_workflow.Schedule

(* ---- the data verbs — ambient, validating, plain functions ---------------------------------------
   create / save / delete are the write API: ordinary functions you call inside a [@workflow] (so they
   run in that workflow's transparent transaction — a raise anywhere rolls them all back). A "transition"
   is just a [@workflow] function that reads a value, changes it, and [save]s it; there is no special
   transition type. Reads (get/all/find) are one-shot; live data is a {!publish}ed publication. *)
let _by_id id = [ Filter.raw (Bson.doc [ ("_id", Bson.str id) ]) ]

let _string_id (def : 'a Def.t) (v : 'a) : string =
  match Sift.encode_checked (Def.codec def) v with
  | Ok bson -> (
      match Bson.get bson "_id" with
      | Some (Bson.String s) -> s
      | _ -> invalid_arg (Def.name def ^ ": by-id ops require a string id field"))
  | Error _ -> invalid_arg (Def.name def ^ ": cannot address an invalid value by id")

(** [get def id] — the aggregate with [_id = id], or [None]. *)
let get (def : 'a Def.t) (id : string) : 'a option =
  match T.find (collection def) ~where:(_by_id id) ~limit:1 () with x :: _ -> Some x | [] -> None

(** All aggregates (a one-shot server read; live data is a publication). *)
let all (def : 'a Def.t) : 'a list = T.find (collection def) ()

let count (def : 'a Def.t) ?where () : int = T.count (collection def) ?where ()

(** [find def ?where ?sort ?skip ?limit ()] — matching aggregates, ordered and windowed in the engine. *)
let find (def : 'a Def.t) ?where ?sort ?skip ?limit () : 'a list = T.find (collection def) ?where ?sort ?skip ?limit ()

let project (def : 'a Def.t) fields ?where ?sort ?skip ?limit () = T.find_p (collection def) fields ?where ?sort ?skip ?limit ()
let aggregate (def : 'a Def.t) row ?where stages = T.aggregate (collection def) row ?where stages

(** [create def v] — store a fresh aggregate (mints its [_id]) and return it. Validates; raises
    {!T.Invalid} on a bad value (rolling back the enclosing transaction). *)
let create (def : 'a Def.t) (v : 'a) : 'a = T.create (collection def) v

(** [save def v] — persist a full aggregate by its [_id] (the transition mechanism: read, change,
    save) and return it — inserted under that id when it isn't stored yet (an upsert: a save is never
    silently dropped). Validates; raises {!T.Invalid} on a bad value (rolling back the transaction). *)
let save (def : 'a Def.t) (v : 'a) : 'a =
  match Sift.encode_checked (Def.codec def) v with
  | Error es -> raise (T.Invalid es)
  | Ok bson -> (
      match Bson.get bson "_id" with
      | None -> invalid_arg (Def.name def ^ ": no _id")
      | Some (Bson.String "") -> create def v (* under the id "" the next new one would take its place *)
      | Some id ->
          let stored = T.collection (collection def) in
          ignore (R.Collection.update stored ~upsert:true (Bson.doc [ ("_id", id) ]) (Update.to_bson (Update.whole (Def.codec def) bson)));
          v)

(** [delete def v] — remove the aggregate by its [_id]. *)
let delete (def : 'a Def.t) (v : 'a) : unit = ignore (remove def ~where:(_by_id (_string_id def v)))

(* Install these verbs as the live backend behind every model's generated [Ticket.create]/[save]/[where]/…
   (the [Coll_writer] seam). Module-init, so any server that links this facade wires it for free, before
   the first request/workflow runs. *)

let () =
  Coll_writer.install
    {
      Coll_writer.create = (fun def v -> create def v);
      save = (fun def v -> save def v);
      delete = (fun def v -> delete def v);
      read = (fun def { where; sort; skip; limit } -> T.find (collection def) ~where ?sort ?skip ?limit ());
      count = (fun def sel -> T.count (collection def) ~where:sel ());
    }

(* Install the server registrar behind a method's [~server] handler (the [Rpc] seam): bridge the
   server's [R.invocation] to the isomorphic [Rpc.invocation] and register through [R.handle]. So a
   method declared in web/methods/ registers its handler for free, module-init, on every server. *)
(* the AMBIENT invocation — Meteor's [this]. Bound around every method handler as it runs (fiber-local
   under Eio, so concurrent connections never share it and it survives the handler's own IO yields; a
   plain ref off-Eio, e.g. a sequential unit test). A web/methods/ handler + its [let%authorize] guard then
   read the caller with NO [inv] parameter, through the isomorphic [Rpc.user_id ()] seam installed below.
   This lives in the server facade — never shipped to the browser — because reactive itself is JS-compiled
   (the js_gate boundary forbids a native dep like Eio in it). *)
let _inv_key : R.invocation Eio.Fiber.key = Eio.Fiber.create_key ()
let _inv_fallback : R.invocation option ref = ref None

let with_invocation (inv : R.invocation) (f : unit -> 'a) : 'a =
  match try `Eio (ignore (Eio.Fiber.get _inv_key)) with Stdlib.Effect.Unhandled _ -> `Plain with
  | `Eio () -> Eio.Fiber.with_binding _inv_key inv f
  | `Plain ->
      let prev = !_inv_fallback in
      _inv_fallback := Some inv;
      Fun.protect f ~finally:(fun () -> _inv_fallback := prev)

let _current_invocation () : R.invocation option =
  match try Eio.Fiber.get _inv_key with Stdlib.Effect.Unhandled _ -> None with Some _ as x -> x | None -> !_inv_fallback

let () =
  Rpc.install
    {
      Rpc.reg =
        (fun m h ->
          once "methods" (R.method_names ()) (Method.name m);
          R.handle m (fun (inv : R.invocation) a ->
              with_invocation inv (fun () ->
                  h
                    {
                      Rpc.user_id = inv.user_id;
                      remote_ip = inv.remote_ip;
                      is_simulation = inv.is_simulation;
                      login_session = inv.login_session;
                      set_user_id = inv.set_user_id;
                    }
                    a)));
    };
  (* bridge the isomorphic [Rpc.user_id ()] / [Rpc.remote_ip ()] to the fiber-local invocation above *)
  (* the one caller: a method's invocation, a publication's socket, else the request's signed-in user *)
  (Fennec_accounts.Accounts.invocation_caller :=
     fun () -> match _current_invocation () with Some i -> Some i.R.user_id | None -> _bound_caller ());
  let user_id = Fennec_accounts.Accounts.me in
  let remote_ip () = match _current_invocation () with Some i -> i.R.remote_ip | None -> None in
  (* what a method's [@limit] takes a token from *)
  let calls = Accounts_rate_limit.make () in
  let charge ~name ~burst ~per_second =
    let caller = match (user_id (), remote_ip ()) with Some user, _ -> user | None, Some ip -> "ip:" ^ Paw.Ip.counts_as ip | None, None -> "" in
    let rule = Accounts_rate_limit.limit ~max_attempts:burst ~window:(float_of_int burst /. per_second) in
    Accounts_rate_limit.allowed calls ~key:(name ^ "\000" ^ caller) rule = Ok ()
  in
  Rpc.install_context ~user_id ~remote_ip ~charge

(* ---- the always-on current-user publication -------------------------------------------------

   [__currentUser] keeps the client's [Accounts.user]/[user_id] signals live over the user DOCUMENT
   — profile / roles / emails / status changes, not merely the auth transition. It is the fennec
   equivalent of Meteor's "null publication" that the accounts package auto-creates: transparent,
   zero userland wiring. Registering it here (module init of the app facade) means any server that
   links {!serve_ddp} installs it for free; the DDP session's [registries ()] rebuild reads
   [R.publications ()] per connection, so it is present on every socket.

   Scope is [pub.user_id] — the cookie-seeded session user the websocket paw threads in. [None]
   (anonymous) yields a never-matching cursor (empty). [Some uid] yields a one-document cursor over
   the SHARED accounts users collection (the SAME name + handle the Accounts store opens, so a
   server-side write through Accounts is visible here — STEP 1 made that true on [:memory:] too).

   A [fields] inclusion projection whitelists EXACTLY the safe public set (the field list of
   {!Accounts_session.public_user_to_doc}: username/emails/roles/status/createdAt/updatedAt/profile,
   [_id] implicit). [services] and [passwordHash] are NEVER listed — minimongo applies the projection
   on the live deltas before the observe callbacks fire (the backend seam), so no secret ever enters
   the beat / merge pipeline even in memory. Belt and suspenders. *)
let current_user_publication = "__currentUser"

let accounts_users_collection = "accounts_users"

(* the safe public projection — an inclusion spec; [_id] rides along by Mongo convention *)
let current_user_fields =
  Bson.doc
    [ ("username", Bson.int 1);
      ("emails", Bson.int 1);
      ("roles", Bson.int 1);
      ("status", Bson.int 1);
      ("createdAt", Bson.int 1);
      ("updatedAt", Bson.int 1);
      ("profile", Bson.int 1) ]

(* a selector that matches no document — the anonymous (user_id = None) case *)
let never_match = Bson.doc [ ("_id", Bson.doc [ ("$in", Bson.array []) ]) ]

(* the reactive handle over the shared accounts users collection, built once *)
let users_reactive : R.Collection.t Lazy.t =
  lazy (R.Collection.create ~name:accounts_users_collection (D.collection ~name:accounts_users_collection ()))

let () =
  R.publish current_user_publication (fun (pub : R.publication) ->
      let selector =
        match pub.user_id with Some uid -> Bson.doc [ ("_id", Bson.str uid) ] | None -> never_match
      in
      R.Cursor (R.cursor (Lazy.force users_reactive) ~selector ~fields:current_user_fields ()));
  (* and its SSR seed: the signed-in viewer's own safe doc, so a signed-in page knows its user on the
     FIRST frame (Accounts.user in a top bar renders server-side, no flash) — the same projection, and
     nothing at all for an anonymous render *)
  Ddp_client.publish ~name:current_user_publication (fun _ ->
      match ssr_viewer () with
      | None -> []
      | Some uid ->
        [ ( accounts_users_collection,
            Option.to_list
              (R.Collection.find_one (Lazy.force users_reactive) ~selector:(Bson.doc [ ("_id", Bson.str uid) ])
                 ~fields:current_user_fields ()) ) ])

(* the DDP websocket paw for the endpoint pipeline *)
let serve_ddp ?path () = RT.paw ?path ()

(* Meteor's [Random] on the server: the isomorphic id + a CSPRNG secret. Each byte picks one of 64
   symbols (256 = 4 x 64, so the draw is uniform). *)
module Random = struct
  include Pulse.Random

  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

  let secret ?(n = 43) () =
    let bytes =
      match open_in_bin "/dev/urandom" with
      | ic -> Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> really_input_string ic n)
      | exception Sys_error msg -> failwith ("Pulse.Random.secret: secure randomness unavailable (/dev/urandom): " ^ msg)
    in
    String.map (fun c -> alphabet.[Char.code c land 63]) bytes
end

(* GridFS over the ambient backend: the D verbs are transaction-aware on every engine, so a put inside a
   workflow commits or rolls back with it. One bucket handle per name (its chunk index ensured once). *)
module Files = struct
  module Store = struct
    type collection = D.collection

    let insert c d = ignore (D.insert c d)
    let find c ~selector ~sort = D.find c (Fennec_mongo_backend.query ~selector ~sort ())
    let remove c sel = D.remove c sel
    let ensure_index c ~name ~keys ~unique = D.ensure_index c ~name ~keys ~unique ~sparse:false
  end

  module G = Gridfs.Make (Store)

  type file = { id : string; filename : string; content_type : string; length : int; uploaded_at : float }

  let buckets : (string, G.bucket) Hashtbl.t = Hashtbl.create 4
  let buckets_lock = Mutex.create ()

  let open_bucket name =
    G.bucket ~files:(D.collection ~name:(name ^ ".files") ()) ~chunks:(D.collection ~name:(name ^ ".chunks") ()) ()

  let bucket_of name =
    Mutex.protect buckets_lock (fun () ->
        match Hashtbl.find_opt buckets name with
        | Some b -> b
        | None ->
          let b =
            try open_bucket name
            with Failure _ when Fennec_mongo_dynamic.Tx.current () <> None ->
              failwith
                (Printf.sprintf
                   "Pulse.Files: bucket %S is used for the first time inside a workflow, and its collections                     cannot be created inside a transaction on the embedded engine. Declare it once at module                     level so it opens at boot: let () = Pulse.Files.declare %S"
                   name name)
          in
          Hashtbl.replace buckets name b;
          b)

  (* buckets the app declared: opened (collections + chunk index) at boot, before any workflow runs *)
  let declared : string list ref = ref []
  let booted = Atomic.make false

  let () =
    Fennec_mongo_dynamic.on_boot (fun () ->
        Atomic.set booted true;
        List.iter (fun name -> ignore (bucket_of name)) (List.rev !declared))

  let declare name =
    if not (List.mem name !declared) then declared := name :: !declared;
    if Atomic.get booted then ignore (bucket_of name)

  let default_type = "application/octet-stream"

  let file_of id doc =
    let date = match Bson.get doc "uploadDate" with Some (Bson.Date ms) -> Int64.to_float ms /. 1000.0 | _ -> 0.0 in
    let content_type =
      match Bson.get doc "metadata" with Some m -> Option.value (Bson.get_string m "contentType") ~default:default_type | None -> default_type
    in
    { id; filename = Option.value (Bson.get_string doc "filename") ~default:""; content_type;
      length = Option.value (Bson.get_int doc "length") ~default:0; uploaded_at = date }

  let put ?(bucket = "fs") ?(content_type = default_type) ~filename bytes =
    let now = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
    G.upload (bucket_of bucket) ~now ~filename ~metadata:(Bson.doc [ ("contentType", Bson.str content_type) ]) bytes

  let stat ?(bucket = "fs") id = Option.map (file_of id) (G.stat (bucket_of bucket) id)

  let get ?(bucket = "fs") id =
    let b = bucket_of bucket in
    match G.stat b id with
    | None -> None
    | Some doc -> Option.map (fun bytes -> (file_of id doc, bytes)) (G.download b id)

  let delete ?(bucket = "fs") id = G.delete (bucket_of bucket) id
end

module Outbox = struct
  type 'a t = { kind : string; codec : 'a Sift.t }

  let defined : (string, unit) Hashtbl.t = Hashtbl.create 8

  let define ?at_once kind codec deliver =
    if Hashtbl.mem defined kind then invalid_arg (Printf.sprintf "Pulse.Outbox.define: %S is defined twice" kind);
    Hashtbl.replace defined kind ();
    Fennec_pulse_workflow.Outbox.register ~kind ?at_once (fun ~id payload ->
        match Sift.decode codec payload with
        | Ok v -> deliver ~id v
        | Error es -> failwith ("the stored payload no longer reads: " ^ Sift.errors_to_string es));
    { kind; codec }

  let send t v = Fennec_pulse_workflow.Outbox.enqueue ~kind:t.kind ~payload:(Sift.to_bson t.codec v)
end
