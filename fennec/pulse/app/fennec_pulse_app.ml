(* The server data facade. Wraps the Reactive/server/Typed functors over the production Dynamic
   backend (mem-or-mongo, chosen by the global Mongo env) into ONE ambient module. A server file
   does: declare collections' publications/methods → done. No functor aliases, no
   per-collection backend threading, no double-declared SSR publication. *)

module Publication = Fennec_pulse_method.Publication
module Method = Fennec_pulse_method.Method
module Filter = Fennec_pulse_sift.Filter

module D = Fennec_data
module R = Fennec_pulse.Reactive.Make (D)
module RT = Fennec_pulse_server.Make (R)
module T = Fennec_pulse.Typed.Make (R)

(* No app-level lifecycle: [Fennec.serve] installs the ambient Eio switch and (for a burrow:// authority)
   opens the mongosh wire endpoint at boot — all from MONGO_URL. Collections resolve via [D.collection]. *)

(* one reactive collection per name (its indexes are reconciled when it is made), re-wrapped per call as a cheap typed handle *)
let _reactives : (string, R.Collection.t) Hashtbl.t = Hashtbl.create 16

let collection (def : 'a Def.t) : 'a T.t =
  let name = Def.name def in
  match Hashtbl.find_opt _reactives name with
  | Some c -> T.over c def
  | None ->
      let c = R.Collection.create ~name (D.collection ~name ()) in
      Hashtbl.replace _reactives name c;
      let t = T.over c def in
      T.prepare ~failed:T.failed t;
      t

(* Open every declared collection at boot — creation, index + validator reconcile — so that schema work
   never lands on a first request's path, and never inside a workflow's transaction (where the embedded
   backend cannot create a collection). Runs from the data layer's boot, before the app's on_start. *)
let () =
  Fennec_data.on_boot (fun () ->
      List.iter (fun (Def.Declared d) -> ignore (collection d)) (Def.declared ()))

(* server writes (used inside method handlers): validating, ambient *)
let writes def what = Drawing.no_change (Def.name def ^ ": " ^ what)
let insert def v = writes def "insert"; T.insert (collection def) v
let insert_many def vs = writes def "insert"; T.insert_many (collection def) vs

(* Seed-if-empty: insert the bootstrap documents only when the collection currently has none.
   Idempotent across restarts, which is what makes the two database lifecycles both behave correctly
   from the SAME [on_start] call:
   - a DURABLE dev DB (burrow) is seeded ONCE — a later `fennec dev` reboot sees the persisted docs
     (count > 0) and skips, so your edits survive instead of being buried under duplicate seed rows;
   - a FRESH `:memory:` / temp e2e DB is always empty at boot, so every test run re-seeds it for a
     clean, deterministic slate.
   [T.count] reads the backing store synchronously server-side (the server IS the source of truth, not
   an async mirror), so it reflects persisted documents. *)
let seed def vs = if T.count (collection def) () = 0 then ignore (insert_many def vs)
let update def ?multi ~where m = writes def "update"; T.update (collection def) ?multi ~where m
let upsert def ?multi ~where m = writes def "update"; T.upsert (collection def) ?multi ~where m
let remove def ~where = writes def "delete"; T.remove (collection def) ~where

(* A publication is sent live, and is in the first page. Both ask the same: live, the caller is whoever is signed in on the socket, and in a page
   whoever has asked for it. Such a page is personal, so each answer for somebody signed in is [Cache-Control: private]. *)
(* who the SSR render is for: the signed-in user of the request being rendered (the identity paw
   {!Fennec.serve} prepends has resolved it onto the ambient conn); [None] outside a request *)
let ssr_viewer () = Option.bind (Paw.Conn.current ()) Fennec_accounts.Accounts.user_id

(* a publication's caller, bound while its window is computed — so [Accounts.me ()] there is the
   socket's user (who may have signed in since the socket opened), not the upgrade request's *)
let _caller_key : string option Eio.Fiber.key = Eio.Fiber.create_key ()
let as_caller (u : string option) f =
  match Eio.Fiber.with_binding _caller_key u f with v -> v | exception Stdlib.Effect.Unhandled _ -> f ()
let _bound_caller () = try Eio.Fiber.get _caller_key with Stdlib.Effect.Unhandled _ -> None
let viewer () = match _bound_caller () with Some caller -> caller | None -> ssr_viewer ()

(* Of two with one name the later one takes the place of the first, and sends what its pages do not expect. But that a name comes
   again is no mistake by itself: a test sets the app up once more, somebody says a publication anew in the console. It is one when a server
   starts with both. *)
let twice : string list Atomic.t = Atomic.make []

let once what names name =
  if List.mem name names then
    let why = Printf.sprintf "there are two %s with the name %S, and only one of them can answer. Give one another name." what name in
    Atomic.set twice (Atomic.get twice @ [ why ])

let mistakes () = Atomic.get twice

let guard : (changes:bool -> string -> unit) ref = ref (fun ~changes:_ _ -> ())

(* What somebody is shown of a collection, and all that it depends on. With a [show] that is what [access] has proved, too: it decides what a row looks like. *)
type as_asked = As_asked : Bson.t * Sort.t option * int option * Bson.t option * 'proved option -> as_asked
type window = { collection : string; cursor : R.Collection.cursor; total : (unit -> int) option; as_asked : as_asked }

let shows_the_same a b =
  let of_ = Result.map (fun window -> window.as_asked) in
  (* functions cannot be compared, and are taken for others *)
  match compare (of_ a) (of_ b) with order -> order = 0 | exception Invalid_argument _ -> false

let publish publication ~access ?(visible = fun _ _ -> []) ?show query =
  let name = Publication.name publication in
  once "publications" (R.publications ()) name;
  let read params =
    match Publication.decode publication params with
    | Some values -> values
    | None -> raise (Fur.Invalid { field = None; reason = "These are not the params of " ^ name ^ ". Reload the page." })
  in
  (* what there is to see for the caller of this moment *)
  let window params =
    let values = read params in
    !guard ~changes:false name;
    let proved = access values in
    let rows = query values in
    let def = rows.Rows.collection and fields = Rows.fields_of rows in
    let selector = Filter.to_bson (Filter.all (rows.where @ visible values proved)) in
    let fields, transform =
      match show with
      | None -> (fields, None)
      | Some show ->
        let part = match fields with Some fields -> Query.Projection.(apply (compile fields)) | None -> Fun.id in
        let codec = Def.codec def in
        (* one that is no longer as its type says can not be shown, and hides nothing by itself *)
        let shown doc =
          match Sift.decode codec doc with
          | Ok row -> part (Sift.to_bson codec (show values proved row))
          | Error _ -> Bson.doc [ ("_id", Option.value (Bson.get doc "_id") ~default:Bson.Null) ]
        in
        (None, Some (R.Collection.Override shown))
    in
    let stored = T.collection (collection def) in
    let cursor = R.Collection.find stored ~selector ?sort:(Option.map Sort.to_bson rows.sort) ?limit:rows.limit ?fields ?transform () in
    { collection = Def.name def; cursor; total = (if rows.total then Some (fun () -> R.Collection.count stored ~selector ()) else None);
      as_asked = As_asked (selector, rows.sort, rows.limit, fields, if show = None then None else Some proved) }
  in
  (* Live, it is asked again when something changes of what it has read to find out: a role, a membership, a record that the query is made of. *)
  R.publish name (fun (pub : R.publication) ->
      let answer () =
        match as_caller pub.user_id (fun () -> window pub.params) with
        | window -> Ok window
        | exception e when Fennec_fur_handler.Refusal.of_exn e <> None -> Error e
      in
      let answered, reads = D.Reads.ask answer in
      if not (D.Reads.none reads) then
        pub.stands_on (fun ~changed ->
            let ground = D.Reads.stand_on reads ~answer:answered ~same:shows_the_same answer ~changed in
            { still = (fun () -> D.Reads.still ground); leave = (fun () -> D.Reads.leave ground) });
      match answered with
      | Ok { cursor; total = None; _ } -> R.Cursor cursor
      | Ok { cursor; total = Some _; _ } -> R.With_total (Publication.key name pub.params, cursor)
      (* what is hidden from somebody is not there: they get nothing, and not that they may not *)
      | Error Fur.Missing -> R.Cursors []
      | Error why -> raise why);
  (* The page of one that fails is shown without it, so the log of the request has to say so *)
  Ddp_client.publish ~name (fun params ->
      RT.logged ?log:(Option.bind (Paw.Conn.current ()) Paw.Conn.access_sink) ~kind:"SUB" name (fun () ->
          let { collection; cursor; total; _ } = as_caller (viewer ()) (fun () -> window params) in
          let in_all count = (Publication.totals, [ Bson.doc (("_id", Bson.str (Publication.key name params)) :: Publication.total (count ())) ]) in
          (collection, R.Collection.fetch cursor) :: Option.to_list (Option.map in_all total)))

let%test_unit "who gets a right, or loses it, has what they subscribed to put right while the socket is open" =
  Fennec_pulse_workflow.Hand_clock.serving @@ fun _sw ->
  let strings name = Def.v name Sift.(seal (record Fun.id |> field (req "_id" string) Fun.id)) in
  let keys = strings "right_keys" and dens = strings "right_dens" in
  let is id = [ Filter.eq Sift.doc_id id ] in
  ignore (insert_many dens [ "warren"; "hollow" ]);
  let has key = T.count (collection keys) ~where:(is key) () > 0 in
  publish (Publication.define "right_open" ~params:Sift.a0) ~access:ignore (fun () -> Rows.of_ dens ());
  publish (Publication.define "right_hidden" ~params:Sift.a0) ~access:(fun () -> if not (has "in") then raise Fur.Missing) (fun () -> Rows.of_ dens ());
  publish (Publication.define "right_told" ~params:Sift.a0) ~access:(fun () -> if not (has "in") then raise (Fur.Forbidden "no")) (fun () -> Rows.of_ dens ());
  publish (Publication.define "right_some" ~params:Sift.a0) ~access:ignore
    ~visible:(fun () () -> if has "all" then [] else is "warren") (fun () -> Rows.of_ dens ());
  let out = ref [] and looks = ref 0 in
  let ch = Paw.Ws_channel.make ~look:(fun () -> incr looks) (fun text -> out := Fennec_ddp.Message.decode text :: !out) in
  RT.serve ch;
  let say m = ch.on_text (Fennec_ddp.Message.encode m) and names = [ "right_open"; "right_hidden"; "right_told"; "right_some" ] in
  let sub name = say (Sub { id = name; name; params = []; have = None }) in
  let heard () = let all = List.rev !out in out := []; all in
  let rows name all = List.length (List.filter (function Fennec_ddp.Message.Added { sub; _ } -> sub = Some name | _ -> false) all) in
  let is_refused all = List.exists (function Fennec_ddp.Message.Nosub { id = "right_told"; error = Some _ } -> true | _ -> false) all in
  let sees what expected ~refused = let all = heard () in
    Hunt_unit.check_eq ~show:(fun l -> String.concat " " (List.map string_of_int l)) what ~expected ~got:(List.map (fun name -> rows name all) names);
    Hunt_unit.check (what ^ ": told so") (is_refused all = refused)
  in
  let again what expected =
    Hunt_unit.check (what ^ ": the channel is asked for a look") (!looks > 0);
    looks := 0;
    Hunt_unit.check (what ^ ": they may stay") (ch.may_stay ());
    let all = heard () in
    Hunt_unit.check (what ^ ": these are asked for again") (all = if expected = [] then [] else [ Again { subs = expected } ]);
    List.iter sub expected
  in
  say (Connect { session = None; version = "1"; support = [ Fennec_ddp.Message.understands_again ] });
  List.iter sub names;
  sees "a guest" [ 2; 0; 0; 1 ] ~refused:true;
  ignore (insert keys "other");
  Hunt_unit.check "the right of somebody else is nothing to them" (!looks = 0);
  ignore (insert keys "in");
  again "a key" [ "right_hidden"; "right_told" ];
  sees "with it" [ 0; 2; 2; 0 ] ~refused:false;
  ignore (insert keys "all");
  again "another" [ "right_some" ];
  sees "with both" [ 0; 0; 0; 2 ] ~refused:false;
  ignore (remove keys ~where:(is "in"));
  again "taken away" [ "right_hidden"; "right_told" ];
  ignore (insert dens "ledge");
  sees "a den is dug, and not told of where the right is gone" [ 1; 0; 0; 1 ] ~refused:true;
  ch.on_close ();
  looks := 0;
  ignore (insert keys "in");
  Hunt_unit.check "a closed socket hears of nothing" (!looks = 0)

(* register a typed method handler (the one client write path) *)
let method_ m handler = R.handle m handler

(* ---- the non-web core, re-exported so a server / collections / workflows file opens ONE module ----
   [transaction] runs a block in the transparent transaction (commit on return, roll back on raise);
   [Workflow]/[Schedule] are the reactions runtime the ppx targets. *)
let transaction f = Burrow_db.transaction f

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

let project (def : 'a Def.t) fields ?where ?sort ?skip ?limit () = T.project (collection def) fields ?where ?sort ?skip ?limit ()
let aggregate (def : 'a Def.t) row ?where stages = T.aggregate (collection def) row ?where stages

(** [create def v] — store a fresh aggregate (mints its [_id]) and return it. Validates; raises
    {!Sift.Invalid} on a bad value, and on one that is taken where the model says [unique] (rolling back the enclosing transaction). *)
let create (def : 'a Def.t) (v : 'a) : 'a = writes def "create"; T.create (collection def) v

(** [save def v] — persist a full aggregate by its [_id] (the transition mechanism: read, change,
    save) and return it — inserted under that id when it isn't stored yet (an upsert: a save is never
    silently dropped). Validates; raises {!Sift.Invalid} on a bad value (rolling back the transaction). *)
let save (def : 'a Def.t) (v : 'a) : 'a = writes def "save"; T.save (collection def) v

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
      (* a component of a live page has here what it has in the browser *)
      read =
        (fun def { where; sort; skip; limit } ->
          if Drawing.now () = Some Both_sides then Ddp_client.read_now (Ddp_client.default ()) def ~where ?sort ?skip ?limit ()
          else T.find (collection def) ~where ?sort ?skip ?limit ());
      count =
        (fun def where ->
          if Drawing.now () = Some Both_sides then List.length (Ddp_client.read_now (Ddp_client.default ()) def ~where ())
          else T.count (collection def) ~where ());
    }

let%test_unit "a component of a live page has of a collection what its page has subscribed to, and what the server alone draws has all; neither changes any" =
  Fennec_pulse_workflow.Hand_clock.serving @@ fun _sw ->
  let dens = Def.v "drawn_dens" Sift.(seal (record Fun.id |> field (req "_id" string) Fun.id)) in
  ignore (insert_many dens [ "warren"; "hollow"; "ledge" ]);
  let seen () = List.sort compare (Coll_writer.all dens ()) and count () = Coll_writer.count dens [] in
  let hollow = Publication.define "one_den" ~params:Sift.a0 in
  publish hollow ~access:(fun () -> count ()) (fun () -> Rows.of_ dens ~where:[ Filter.eq Sift.doc_id "hollow" ] ());
  let is what expected got = Hunt_unit.check_eq ~show:(String.concat " ") what ~expected ~got in
  Fur.Data.with_context (fun () ->
      is "what is not drawn has all" [ "hollow"; "ledge"; "warren" ] (seen ());
      Drawing.during The_server (fun () -> is "nor has a page of the server less" [ "hollow"; "ledge"; "warren" ] (seen ()));
      Drawing.during Both_sides (fun () ->
          is "a live one nothing by itself" [] (seen ());
          ignore (Fur.peek (Rows.subscribe hollow ()));
          is "and then what the publication sends" [ "hollow" ] (seen ());
          Hunt_unit.check "it counts the same" (count () = 1);
          let refused f = match f () with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why "while a page is drawn" in
          Hunt_unit.check "and may change none"
            (List.for_all refused
               [ (fun () -> ignore (Coll_writer.create dens "burrow")); (fun () -> Coll_writer.delete dens "ledge"); (fun () -> ignore (remove dens ~where:[])) ]));
      Hunt_unit.check "all are still there" (count () = 3))

(* Install the server registrar behind a method's [~server] handler (the [Rpc] seam): bridge the
   server's [R.invocation] to the isomorphic [Rpc.invocation] and register through [R.handle]. So a
   method declared in web/methods/ registers its handler for free, module-init, on every server. *)
(* the AMBIENT invocation — Meteor's [this]. Bound around every method handler as it runs (fiber-local
   under Eio, so concurrent connections never share it and it survives the handler's own IO yields; a
   plain ref off-Eio, e.g. a sequential unit test). The [access] and [call] of a web/methods/ file then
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
                  !guard ~changes:true (Method.name m);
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

(* With IPv6 it is a whole network that counts: another address of it for each call does not help. *)
let%test_unit "whom the limit of a method counts: who has signed in, or else who has the address" =
  let howl =
    Pulse.method_ "howl" ~args:(Sift.a1 Sift.string) ~result:Sift.string
      ~server:(fun _ words -> Pulse.limit ~name:"howl" ~burst:2 ~per_second:0.001 (); words ^ "!") ()
  in
  let calls ?user ip =
    match R.apply ~user_id:user ~remote_ip:(Some ip) (Method.name howl) [ Bson.String "ow" ] with _ -> true | exception Pulse.Forbidden _ -> false
  in
  let is what expected got = Hunt_unit.check what (got = expected) in
  is "two at once, and no third" [ true; true; false ] (List.map calls [ "203.0.113.7"; "203.0.113.7"; "203.0.113.7" ]);
  is "somebody else has two, too" [ true ] (List.map calls [ "203.0.113.8" ]);
  is "a network of IPv6 counts once" [ true; true; false; true ] (List.map calls [ "2001:db8:1:2::1"; "2001:db8:1:2::2"; "2001:db8:1:2::3"; "2001:db8:1:3::1" ]);
  is "a user is one wherever they are" [ true; true; false ] (List.map (calls ~user:"ada") [ "203.0.113.7"; "2001:db8:1:2::1"; "198.51.100.1" ])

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
let serve_ddp ?path ?origins () = RT.paw ?path ?origins ()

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

  let%fixture all_of alphabet = String.for_all (String.contains alphabet)

  let%test "an id has 17 letters that nobody mistakes for another, and is another one each time" =
    let ids = List.init 1000 (fun _ -> id ()) in
    List.for_all (fun one -> String.length one = 17 && all_of "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz" one) ids
    && List.length (List.sort_uniq compare ids) = 1000 && String.length (id ~n:8 ()) = 8

  let%test "a secret has 256 bits, or as many letters as are asked for, and can stand in an address" =
    String.length (secret ()) = 43 && all_of alphabet (secret ~n:1000 ()) && String.length (secret ~n:64 ()) = 64 && secret () <> secret ()

  let%test "what Stdlib.Random has is there, too" = let n = int 10 in n >= 0 && n < 10
end

(* GridFS in the app's database: a put inside a workflow commits or rolls back with it *)
module Files = struct
  module G = Burrow_core.Gridfs.Make (struct include D type collection = D.collection end)

  type file = { id : string; filename : string; content_type : string; length : int; uploaded_at : float }

  let buckets : (string, G.t) Hashtbl.t = Hashtbl.create 4
  let buckets_lock = Mutex.create ()

  let bucket_of name =
    Mutex.protect buckets_lock (fun () ->
        match Hashtbl.find_opt buckets name with
        | Some b -> b
        | None ->
          let b = G.bucket ~name (fun name -> D.collection ~name ()) in
          (* its index would be gone with the transaction *)
          if not (Burrow_db.in_transaction ()) then Hashtbl.replace buckets name b;
          b)

  let default_type = "application/octet-stream"

  let file_of id doc =
    let date = match Bson.get doc "uploadDate" with Some (Bson.Date ms) -> Int64.to_float ms /. 1000.0 | _ -> 0.0 in
    let content_type =
      match Bson.get doc "metadata" with Some m -> Option.value (Bson.get_string m "contentType") ~default:default_type | None -> default_type
    in
    { id; filename = Option.value (Bson.get_string doc "filename") ~default:""; content_type;
      length = Option.value (Bson.get_int doc "length") ~default:0; uploaded_at = date }

  let put ?(bucket = "fs") ?(content_type = default_type) ~filename bytes =
    Drawing.no_change "Pulse.Files.put";
    G.put (bucket_of bucket) ~filename ~metadata:(Bson.doc [ ("contentType", Bson.str content_type) ]) bytes

  let stat ?(bucket = "fs") id = Option.map (file_of id) (G.stat (bucket_of bucket) id)

  let get ?(bucket = "fs") id =
    let b = bucket_of bucket in
    match G.stat b id with
    | None -> None
    | Some doc -> Option.map (fun bytes -> (file_of id doc, bytes)) (G.get b id)

  let delete ?(bucket = "fs") id = Drawing.no_change "Pulse.Files.delete"; G.remove (bucket_of bucket) id

  let%test_unit "a file comes back as it was put there, and one of a workflow that raised is not there" =
    Fennec_pulse_workflow.Hand_clock.serving @@ fun _sw ->
    let big = String.init 600_000 (fun i -> Char.chr (i * 7 mod 256)) and before = Unix.gettimeofday () in
    let id = put ~filename:"cv.pdf" ~content_type:"application/pdf" big in
    let file, bytes = Option.get (get id) in
    Hunt_unit.check "of several chunks" (bytes = big && stat id = Some file);
    Hunt_unit.check "with its name, type and length" ((file.filename, file.content_type, file.length) = ("cv.pdf", "application/pdf", 600_000));
    Hunt_unit.check "and when that was" (file.uploaded_at >= before -. 1. && file.uploaded_at <= Unix.gettimeofday () +. 1.);
    let empty = put ~filename:"empty.txt" "" in
    Hunt_unit.check "an empty file is one" (match get empty with Some (f, b) -> b = "" && f.length = 0 && f.content_type = default_type | None -> false);
    let avatar = put ~bucket:"avatars" ~filename:"a.png" "png" in
    Hunt_unit.check "each bucket has its own" (get avatar = None && get ~bucket:"avatars" avatar <> None);
    delete id;
    delete "000000000000000000000000";
    Hunt_unit.check "deleted, it is gone" (get id = None && stat id = None);
    let ghost = ref "" in
    Hunt_unit.check "it raised" (Hunt_unit.raised (fun () -> Burrow_db.transaction (fun () -> ghost := put ~filename:"ghost.txt" "boo"; raise Exit)) = Some Exit);
    Hunt_unit.check "nothing is left of it" (!ghost <> "" && get !ghost = None)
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

  let send t v =
    Drawing.no_change "Pulse.Outbox.send";
    Fennec_pulse_workflow.Outbox.enqueue ~kind:t.kind ~payload:(Sift.to_bson t.codec v)
end
