(* The browser DDP client. Opens a WebSocket to the server's /websocket, runs the DDP handshake, and
   feeds sub-tagged data deltas into a live merge store ({!Fennec_pulse_live}). [subscribe] dedups +
   refcounts by (name, params) and tracks readiness; [find]/[aggregate] are the reactive Fur queries
   over the merged cache; [call] invokes a server method (its data change returns via the open
   subscription as a normal delta).

   OFFLINE BY DEFAULT: a network drop degrades gracefully with no userland code. [find] keeps
   rendering the cache; optimistic stubs keep applying instantly; method calls buffer (the unacked
   list) in order. NOTHING ELSE queues — the server session dies with the socket, so the reconnect
   handshake REBUILDS everything from client state: Connect (session resume) → resubscribe every
   live subscription (with resync_begin, so the fresh snapshots + [ready] quiescence heal the cache)
   → re-send the buffered methods verbatim, oldest first (at-least-once). A HEARTBEAT (DDP ping every
   15s, 10s pong deadline) detects silent network death (wifi gone, no FIN) and force-closes the
   socket so the reconnect loop takes over; [status]/[pending_writes] are Fur signals for offline
   affordances. With [?persist] (the PWA tiers) the cache AND the write outbox survive reloads:
   snapshots restore as seeds (tentative → quiesced by the next live ready), the outbox re-issues
   with fresh ids + original seeds, and stubs replay byte-identically. Browser-only. *)

module Msg = Fennec_ddp.Message
module MS = Fennec_pulse_live.Merge_store
module Live = Fennec_pulse_live.Live
module Seed = Fennec_pulse_live.Seed
module Outbox = Fennec_pulse_live.Outbox

(* the key the SSR embedded this subscription's hydration docs under (Fur's seed table) *)
let seed_key name params = "ddp:" ^ Publication.key name params

let after seconds f = let (_ : unit -> unit) = Fur_platform.set_timeout seconds f in ()
let say how what = ignore (Fur_js.call (Fur_js.get Fur_js.window "console") how [| Fur_js.text what |])

(* one deduped subscription: identical (name, params) share this state (and its [ready] signal),
   refcounted so the server sub is torn down only when the last holder stops. [name]/[params] are
   kept so the subscription can be replayed verbatim on reconnect. *)
type sub_state = {
  id : string;
  name : string;
  params : Bson.t list;
  mutable refcount : int;
  ready_sig : bool Fur.signal;
  mutable refusal : (string * string) option; (* why the server sends nothing: a code and the reason *)
}

type subscription = { ready : bool Fur.signal; stop : unit -> unit }

type t = {
  live : Live.t;
  subs : (string, sub_state) Hashtbl.t; (* Publication.key (name,params) → state *)
  by_id : (string, sub_state) Hashtbl.t; (* sub id → state, for ready/nosub *)
  mutable subc : int;
  mutable methodc : int;
  mutable session_id : string option; (* captured from Connected; replayed for DDP session resume *)
  (* in-flight method calls awaiting their Result: id → the resolver invoked with Ok value /
     Error (code, reason) (the typed path decodes inside its resolver) *)
  methods_pending : (string, (Bson.t, string * string) result -> unit) Hashtbl.t;
  (* UNACKNOWLEDGED method frames (newest first), re-sent verbatim after a reconnect — Meteor's
     at-least-once semantics: a method lost to a dropped socket re-executes rather than dangling
     forever (same id, same seed; write idempotency is the app's concern, exactly as in Meteor).
     Method frames bypass the pre-open queue and ride ONLY this list, so they can't double-send. *)
  mutable unacked : (string * string) list;
  (* THE one send primitive: raw socket send when open, silently dropped otherwise — every frame
     category is rebuilt by the reconnect handshake (subs from t.subs, methods from unacked), so
     queueing frames offline would only produce duplicates *)
  mutable send_if_open : string -> unit;
  (* running optimistic simulations: method id → its sim sub; dropped (server truth revealed) when
     the method's [updated] arrives *)
  sims : (string, string) Hashtbl.t;
  status_sig : [ `Connected | `Connecting | `Waiting ] Fur.signal; (* for offline affordances *)
  pending_sig : int Fur.signal; (* buffered/unacknowledged method count ("saving… N pending") *)
  refused_sig : (string * (string * string)) list Fur.signal; (* the names of the refused subscriptions, and why *)
  mutable awaiting_pong : bool; (* heartbeat: set on ping, cleared by ANY incoming frame *)
  mutable v2 : bool; (* the server spoke a v2 extension (fennecUser) → delta resync is safe *)
  (* PWA persistence (tier 2+3): the storage namespace, None = off. Sub snapshots persist (debounced
     + on ready) under "sub:<key>"; the write outbox under "outbox" (mid-paired in memory, codec'd
     without mids — fresh ids remint on restore). *)
  persist : string option;
  mutable outbox : (string * Outbox.entry) list; (* (mid, entry), newest first; mirrors unacked *)
  mutable persist_scheduled : bool; (* the snapshot debounce flag *)
  dirty_subs : (string, unit) Hashtbl.t; (* sub ids touched since the last snapshot flush *)
  mutable closed : bool; (* set by [close]: stops the reconnect loop (and lets a fired timer bail) *)
  mutable ws : Fur_js.t option; (* the live socket, so [close] can shut it *)
}

(* the outbox storage key is TAB-scoped (a sessionStorage-persisted suffix): two tabs sharing one
   persist namespace must not clobber or double-execute each other's pending writes — sessionStorage
   is per-tab and survives that tab's reloads, exactly the right lifetime *)
let outbox_key () =
  let name = "fennec:tab" in
  match Kv.Tab.get name with
  | Some id -> "outbox:" ^ id
  | None ->
      let id = Query.Id.random_id () in
      Kv.Tab.put name id;
      "outbox:" ^ id

(* persist the outbox NOW (writes are precious; no debounce) *)
let persist_outbox t =
  match t.persist with
  | None -> ()
  | Some ns -> Kv.put ~ns (outbox_key ()) (Outbox.encode (List.rev_map snd t.outbox))

(* per-sub snapshot budget: above it the sub's persistence degrades gracefully (warn once, live
   behavior unchanged) — a 100MB-class subscription must not jank the main thread or blow the quota *)
let _snapshot_budget = 2_000_000
let _budget_warned : (string, unit) Hashtbl.t = Hashtbl.create 4

let persist_one t ns key (st : sub_state) =
  let payload = Seed.encode (MS.snapshot_sub (Live.store t.live) ~sub:st.id) in
  if String.length payload > _snapshot_budget then begin
    if not (Hashtbl.mem _budget_warned key) then begin
      Hashtbl.replace _budget_warned key ();
      say "warn"
        ("fennec/persist: snapshot for '" ^ key ^ "' exceeds the per-sub budget — not persisted (live behavior unchanged; window the publication)")
    end
  end
  else Kv.put ~ns ("sub:" ^ key) payload

(* persist the DIRTY subs' snapshots (the SEED format — restores via the normal seed path). Dirty
   tracking rides the sub tags every delta carries, so a hot feed snapshots only itself. *)
let persist_subs t =
  match t.persist with
  | None -> ()
  | Some ns ->
      Hashtbl.iter
        (fun sid () ->
          match Hashtbl.find_opt t.by_id sid with
          | Some st -> persist_one t ns (Publication.key st.name st.params) st
          | None -> ())
        t.dirty_subs;
      Hashtbl.reset t.dirty_subs

(* which sub a data delta belongs to; [None] = untagged (a standard-DDP server) → all subs dirty *)
let delta_sub = function
  | Msg.Added { sub; _ } | Msg.Changed { sub; _ } | Msg.Removed { sub; _ } -> sub
  | _ -> None (* ordered/standard-DDP deltas are untagged → conservatively mark all subs dirty *)

let mark_dirty t = function
  | Some sid -> Hashtbl.replace t.dirty_subs sid ()
  | None -> Hashtbl.iter (fun _ (st : sub_state) -> Hashtbl.replace t.dirty_subs st.id ()) t.subs

(* debounced: data deltas arrive in bursts; one snapshot a second is plenty *)
let schedule_persist t =
  if t.persist <> None && not t.persist_scheduled then begin
    t.persist_scheduled <- true;
    after 1. (fun () ->
        t.persist_scheduled <- false;
        if not t.closed then persist_subs t)
  end

let set_refusal t st refusal =
  if st.refusal <> refusal then begin
    st.refusal <- refusal;
    Fur.set t.refused_sig
      (List.sort compare
         (Hashtbl.fold (fun _ st all -> match st.refusal with Some why -> (st.name, why) :: all | None -> all) t.by_id []))
  end

let mark_ready t id =
  match Hashtbl.find_opt t.by_id id with
  | None -> ()
  | Some st -> set_refusal t st None; Fur.set st.ready_sig true

(* A subscription that the server refuses, or that failed there, has no documents. It is not ready with none: that would say to
   whoever reads the page that there is nothing. *)
let mark_refused t id (e : Msg.error) =
  match Hashtbl.find_opt t.by_id id with
  | None -> ()
  | Some st ->
    let reason = Option.value e.reason ~default:"" in
    MS.sub_stopped (Live.store t.live) id;
    Fur.set st.ready_sig false;
    set_refusal t st (Some (e.code, reason));
    say "error" (String.concat "" [ "fennec: the subscription to \""; st.name; "\" is refused ("; e.code; "): "; reason ])

(* Re-send a [Sub] over [send], with the v2 delta-resync payload (WHAT
   WE HOLD) when the server is v2 — the server then skips matching docs and, at [ready], emits explicit
   removed for the docs we still hold that no longer match. This serves THREE callers:
   - [Again]: the server has stopped some subscriptions, because their user may see more now, or less.
   - reconnect (onopen): the server session is fresh, so re-running each publication rebuilds it; the
     delta payload makes a warm reconnect download only the difference.
   - an in-session identity change (Msg.User, login/logout/user-switch): the server's [set_user_id]
     already updated the connection's user and pushed Msg.User; a fresh Sub with the SAME id makes the
     server stop the old pub (still scoped to the old identity) and re-run it under the NEW user_id —
     so [__currentUser] (and any user-scoped publication) re-scopes. On login the new user's doc is
     added; on logout the now-unmatched doc is removed via the resync [ready]. Zero userland code. *)
let resubscribe t ~send (st : sub_state) =
    let have =
      if not t.v2 then None
      else
        Some
          (List.map
             (fun (coll, docs) ->
               ( coll,
                 List.filter_map
                   (fun d ->
                     match Bson.get d "_id" with
                     | Some (Bson.String id) | Some (Bson.Object_id id) ->
                         let fields =
                           match d with
                           | Bson.Document kvs -> List.filter (fun (k, _) -> k <> "_id") kvs
                           | _ -> []
                         in
                         Some (id, Fennec_ddp.Doc_hash.fields fields)
                     | _ -> None)
                   docs ))
             (MS.snapshot_sub (Live.store t.live) ~sub:st.id))
    in
    if have = None then MS.resync_begin (Live.store t.live) st.id;
    send (Msg.encode (Msg.Sub { id = st.id; name = st.name; params = st.params; have }))

let resubscribe_all t ~send = Hashtbl.iter (fun _ st -> resubscribe t ~send st) t.subs

(* What this page may show has changed, maybe the page is nothing for them any more. The server knows, so it is asked, and what it says then is shown: the
   page for what is not there, or the login. A server that cannot be reached says nothing. *)
let look_at_the_page () =
  let location () = Fur_js.(get window "location") in
  let address () = Fur_js.(to_text (get (location ()) "pathname") ^ to_text (get (location ()) "search")) in
  let here = address () and request = Jsoo_runtime.Js.new_obj (Fur_js.get Fur_js.window "XMLHttpRequest") [||] in
  let on name args = Fur_js.call request name args in
  ignore (on "open" [| Fur_js.text "HEAD"; Fur_js.text here |]);
  Fur_js.set request "onload"
    (Fur_js.callback (fun _ ->
         let status = Fur_js.(to_number (get request "status")) and answered_by = Fur_js.(to_text (get request "responseURL")) in
         let is_elsewhere = status = 200. && not (String.ends_with ~suffix:here answered_by) in
         if (is_elsewhere || (status >= 400. && status < 500.)) && address () = here then ignore (Fur_js.call (location ()) "reload" [||])));
  ignore (on "send" [||])

(* route one decoded message: data deltas → merge store (via the shared Wire_route); control frames
   are this client's concern (they touch session/subscription state) *)
let handle t raw =
  t.awaiting_pong <- false;
  (* any inbound traffic proves the link is alive *)
  match try Some (Msg.decode raw) with _ -> None with
  | None -> say "warn" ("fennec/ddp: dropped an undecodable frame: " ^ raw)
  | Some m ->
      let box = Live.store t.live in
      if Fennec_pulse_live.Wire_route.apply_delta box m then begin
        mark_dirty t (delta_sub m);
        schedule_persist t
      end
      else
        match m with
        | Msg.Connected { session } -> t.session_id <- Some session (* for session resume on reconnect *)
        | Msg.User { id } ->
            t.v2 <- true; (* the capability beacon: this server understands the v2 extensions *)
            (
            (* transparent identity hygiene: the persisted cache belongs to ONE user — on a pushed
               identity change (login/logout/user-switch), purge the namespace and adopt the new
               owner. Zero userland code; one user's data never leaks to the next. *)
            match t.persist with
            | None -> ()
            | Some ns ->
                let owner = Kv.get ~ns "owner" in
                let now = Option.value id ~default:"" in
                if owner <> Some now then begin
                  (match owner with Some _ -> Kv.purge ~ns | None -> ());
                  Kv.put ~ns "owner" now
                end);
            (* re-scope every live subscription to the NEW identity: the server already rebound the
               connection's user (set_user_id) before pushing this Msg.User, so a fresh Sub re-runs each
               user-scoped publication under the new user_id. This is what keeps __currentUser (and the
               Accounts.user/user_id signals derived from it) live across an in-session login/logout. *)
            resubscribe_all t ~send:t.send_if_open
        | Msg.Again { subs } ->
          List.iter (fun id -> Option.iter (resubscribe t ~send:t.send_if_open) (Hashtbl.find_opt t.by_id id)) subs;
          look_at_the_page ()
        | Msg.Ready { subs } ->
            (* quiescence: drop seeded/stale docs the live snapshot didn't re-confirm, then mark ready *)
            List.iter
              (fun id ->
                MS.quiesce box id;
                mark_ready t id;
                Hashtbl.replace t.dirty_subs id ())
              subs;
            persist_subs t (* a clean truth point: snapshot the readied subs immediately *)
        | Msg.Nosub { id; error = Some why } -> mark_refused t id why
        | Msg.Nosub { id; error = None } -> mark_ready t id (* the end of a subscription, mostly one that we stopped *)
        | Msg.Ping { id } -> t.send_if_open (Msg.encode (Msg.Pong { id }))
        | Msg.Result { id; error; result } ->
            (* acknowledged: never re-sent, and resolve the awaiting caller (call_result/call_m) *)
            t.unacked <- List.filter (fun (i, _) -> i <> id) t.unacked;
            t.outbox <- List.filter (fun (i, _) -> i <> id) t.outbox;
            persist_outbox t;
            Fur.set t.pending_sig (List.length t.unacked);
            (match Hashtbl.find_opt t.methods_pending id with
            | Some resolve ->
                Hashtbl.remove t.methods_pending id;
                resolve
                  (match error with
                  | Some e -> Error (e.Msg.code, Option.value e.Msg.reason ~default:"")
                  | None -> Ok (Option.value result ~default:Bson.Null))
            | None -> ())
        | Msg.Updated { methods } ->
            (* the server's write fence has passed: its data deltas for these methods have ARRIVED,
               so reveal server truth — dropping each method's simulation is one sub_stopped (the
               merge store's precedence fallthrough IS the rollback) *)
            List.iter
              (fun mid ->
                match Hashtbl.find_opt t.sims mid with
                | Some simid ->
                    MS.sub_stopped box simid;
                    Hashtbl.remove t.sims mid
                | None -> ())
              methods
        | Msg.Failed _ -> () (* DDP version mismatch — nothing to renegotiate; proceed best-effort *)
        | _ -> ()

(* the one method-send path: mint the id, register the resolver, record the frame as unacknowledged
   (the reconnect path re-sends it verbatim), and put it on the wire if the socket is open — methods
   never ride the pre-open queue, so a frame can't go out twice *)
let send_method t ~name ~params ~random_seed (resolve : (Bson.t, string * string) result -> unit) :
    string =
  t.methodc <- t.methodc + 1;
  let id = "m" ^ string_of_int t.methodc in
  let frame = Msg.encode (Msg.Method { method_ = name; params; id; random_seed }) in
  Hashtbl.replace t.methods_pending id resolve;
  t.unacked <- (id, frame) :: t.unacked;
  (* the persistent outbox (PWA): writes survive a reload as (name, params, seed) *)
  (if t.persist <> None then begin
     let seed = match random_seed with Some (Bson.String s) -> Some s | _ -> None in
     t.outbox <- (id, { Outbox.name; params; seed }) :: t.outbox;
     persist_outbox t
   end);
  Fur.set t.pending_sig (List.length t.unacked);
  t.send_if_open frame;
  id

(* the PWA head snippet plants <meta name="fennec-persist">: persistence turns on ADAPTIVELY when
   the app is a PWA, with zero client code — the explicit ?persist still overrides *)
let auto_persist () =
  match Fur_js.find "meta[name=fennec-persist]" with
  | Some it -> Fur_js.attribute it "content"
  | None -> None
  | exception _ -> None (* a program without a page, as node runs it *)

(* B1: frame-coalesced reactivity — schedule recomputes on animation frames so a burst of deltas
   (replay, resync, hot feed) is ONE re-render per collection per frame. Installed once. *)
let _raf_installed = ref false

(* live-data flushes coalesce to one per animation frame — but a frame is not guaranteed: browsers
   PAUSE requestAnimationFrame for a background tab AND for an occluded/minimized window (while
   [document.visibilityState] still reads "visible"). Riding rAF alone, a covered chat window applied
   no live data at all — logins rendered (they flush on a microtask) while every collection view
   stayed empty. So each flush races rAF against a short timer and runs ONCE, whichever fires first:
   a visible page keeps per-frame coalescing; a hidden one still applies its data. *)
let raf_fallback = 0.1

let install_raf_scheduler () =
  if not !_raf_installed then begin
    _raf_installed := true;
    Live.set_scheduler (fun k ->
        let ran = ref false in
        let once () = if not !ran then (ran := true; k ()) in
        ignore (Fur_js.call Fur_js.window "requestAnimationFrame" [| Fur_js.callback (fun _ -> once ()) |]);
        after raf_fallback once)
  end

(* the ONE page connection — a browser page talks to one server, so [connect] records it as the
   ambient default that the per-model [Collection] views read through (no [client] threading) *)
let _default : t option ref = ref None
let default_opt () = !_default

(* the DDP frame log — Meteor's DDP-inspector, built in: [localStorage["fennec.ddp.debug"] = "1"] (then
   reload) prints every frame in both directions to the console, ↑ out / ↓ in. Read ONCE per
   connection, so it costs a bool test per frame when off. *)
let frame_log_enabled () = match Kv.Page.get "fennec.ddp.debug" with None | Some ("" | "0") -> false | Some _ -> true
let log_frame dir frame = say "debug" (String.concat " " [ "fennec/ddp"; dir; frame ])

let shut t = Option.iter (fun ws -> try ignore (Fur_js.call ws "close" [||]) with _ -> ()) t.ws

let connect ?(path = "/websocket") ?persist ?chrome () : t =
  install_raf_scheduler ();
  let persist = match persist with Some _ as p -> p | None -> auto_persist () in
  let location name = Fur_js.(to_text (get (get window "location") name)) in
  let url = String.concat "" [ (if location "protocol" = "https:" then "wss://" else "ws://"); location "host"; path; (match Fennec_texts.all () with [ _ ] -> "" | _ -> "?lang=" ^ Fennec_texts.lang ()) ] in
  let t =
    { live = Live.create (); subs = Hashtbl.create 16; by_id = Hashtbl.create 16;
      subc = 0; methodc = 0; session_id = None; methods_pending = Hashtbl.create 16; unacked = [];
      send_if_open = (fun _ -> ()); sims = Hashtbl.create 8; status_sig = Fur.signal `Connecting;
      pending_sig = Fur.signal 0; refused_sig = Fur.signal []; awaiting_pong = false; v2 = false; persist; outbox = [];
      persist_scheduled = false; dirty_subs = Hashtbl.create 8; closed = false; ws = None }
  in
  _default := Some t; (* the ambient page connection *)
  (* PWA outbox restore (tier 3): every write that survived the reload re-issues with a FRESH id
     and its ORIGINAL seed, and its stub re-runs (Method.stub_replay) — the deterministic seed
     streams remint identical optimistic ids, so the rows reappear exactly as they were, BEFORE the
     socket even opens. Results are fire-and-forget post-reload (the resolvers died with the page). *)
  (match persist with
  | None -> ()
  | Some ns ->
      let entries = Outbox.decode (Option.value (Kv.get ~ns (outbox_key ())) ~default:"") in
      Kv.del ~ns (outbox_key ());
      List.iter
        (fun (e : Outbox.entry) ->
          let mid =
            send_method t ~name:e.Outbox.name ~params:e.Outbox.params
              ~random_seed:(Option.map (fun x -> Bson.String x) e.Outbox.seed)
              (fun _ -> ())
          in
          match e.Outbox.seed with
          | Some seed -> (
              match Method.stub_replay e.Outbox.name with
              | Some replay ->
                  let simid = "sim:" ^ mid in
                  (try replay e.Outbox.params (Fennec_pulse_live.Sim.writes (Live.store t.live) ~sim:simid ~seed)
                   with _ -> ());
                  Hashtbl.replace t.sims mid simid
              | None -> ())
          | None -> ())
        entries);
  (* NO offline frame queue, deliberately: the server session dies with the socket, so every frame
     category is rebuilt from client state on reconnect (subs from t.subs, methods from unacked) —
     queueing raw frames would only double-send. [send_if_open] silently drops when not open. *)
  let is_open = ref false in
  let frame_log = frame_log_enabled () in
  let backoff = ref 0.5 in (* seconds: exponential, capped at 30; reset on a clean open *)
  let rec open_socket () =
    is_open := false;
    Fur.set t.status_sig `Connecting;
    let ws = Jsoo_runtime.Js.new_obj (Fur_js.get Fur_js.window "WebSocket") [| Fur_js.text url |] in
    let on name f = Fur_js.set ws name (Fur_js.callback f) in
    t.ws <- Some ws;
    let raw str =
      if frame_log then log_frame "↑" str;
      ignore (Fur_js.call ws "send" [| Fur_js.text str |])
    in
    t.send_if_open <- (fun str -> if !is_open then raw str);
    on "onopen" (fun _ ->
           is_open := true;
           backoff := 0.5; (* connected — reset the backoff *)
           Fur.set t.status_sig `Connected;
           raw (Msg.encode (Msg.Connect { session = t.session_id; version = "1"; support = [ "1"; Msg.understands_again ] }));
           (* resubscribe + resync every live subscription. Against a v2 server (the fennecUser
              beacon was seen), send WHAT WE HOLD (delta resync): the server skips matching docs and
              sends explicit removed for dead ones — a warm reconnect downloads only the difference,
              and no tentative/quiesce pass is needed. Otherwise (first connect, stock server):
              re-mark docs tentative and let the full replay + ready quiescence heal. (Shared with the
              Msg.User identity-change path — see resubscribe_all.) *)
           resubscribe_all t ~send:raw;
           (* flush the offline buffer: every unacknowledged method, oldest first, verbatim *)
           List.iter (fun (_, frame) -> raw frame) (List.rev t.unacked));
    on "onmessage" (fun ev ->
           let data = Fur_js.(to_text (get ev "data")) in
           if frame_log then log_frame "↓" data;
           handle t data);
    (* a dropped socket → reconnect with backoff (the browser fires onclose after an error too) *)
    on "onclose" (fun _ ->
           is_open := false;
           Fur.set t.status_sig `Waiting;
           (* don't reconnect once [close] was called; a timer scheduled just before [close] also
              re-checks the flag when it fires, so a finished client never reopens a socket *)
           if not t.closed then begin
             let delay = !backoff in
             backoff := Float.min (delay *. 2.) 30.;
             after delay (fun () -> if not t.closed then open_socket ())
           end)
  in
  open_socket ();
  (* HEARTBEAT: silent network death (wifi gone — no FIN, no onclose) would leave the client
     believing it is online for minutes. A DDP ping every 15s with a 10s deadline detects it: any
     inbound frame counts as life ([handle] clears the flag); a missed deadline force-closes the
     socket, and the normal reconnect loop (with its resubscribe + buffered-method flush) heals. *)
  let rec heartbeat () =
    if not t.closed then begin
      (if !is_open then begin
         t.awaiting_pong <- true;
         t.send_if_open (Msg.encode (Msg.Ping { id = None }));
         after 10. (fun () -> if (not t.closed) && !is_open && t.awaiting_pong then shut t)
       end);
      after 15. heartbeat
    end
  in
  after 15. heartbeat;
  (* the status chrome: on by default in PWA mode (persistence active), explicit ~chrome overrides *)
  if Option.value chrome ~default:(persist <> None) then Status_chip.mount ~status:t.status_sig ~pending:t.pending_sig;
  t

(* tear the client down: stop reconnecting, drop any running simulations (their methods can never
   resolve now), and shut the live socket. After this the client is inert. Idempotent. *)
(* the ambient page connection — opened on first use at the default path, the way Meteor's client
   connects to its own origin without being asked: a component just subscribes or calls. An explicit
   [connect] (another path, PWA persistence) that runs first — at module init — is the one used. *)
let default () = match !_default with Some t -> t | None -> connect ()

let close t =
  t.closed <- true;
  Hashtbl.iter (fun _ simid -> MS.sub_stopped (Live.store t.live) simid) t.sims;
  Hashtbl.reset t.sims;
  shut t

let subscribe t ~name ?(params = []) () : subscription =
  let key = Publication.key name params in
  let st =
    match Hashtbl.find_opt t.subs key with
    | Some st ->
        st.refcount <- st.refcount + 1;
        st
    | None ->
        t.subc <- t.subc + 1;
        let st = { id = "s" ^ string_of_int t.subc; name; params; refcount = 1; ready_sig = Fur.signal false; refusal = None } in
        Hashtbl.replace t.subs key st;
        Hashtbl.replace t.by_id st.id st;
        (* flicker-free hydration: if the SSR embedded this sub's docs (Fur's seed table), install
           them under this sub id and mark ready BEFORE sending the live Sub — so the first paint
           matches the server HTML; the live Sub then re-confirms + streams deltas under the same id. *)
        (match Fur.Data.seed (seed_key name params) with
        | Some payload ->
          (* install each collection's docs under the collection the SERVER declared (they ride in the
             payload as {c;d} groups) — handles a publication that feeds one OR several collections *)
          List.iter
            (fun (collection, docs) -> try MS.seed (Live.store t.live) ~sub:st.id ~collection docs with _ -> ())
            (Seed.decode payload);
          Fur.set st.ready_sig true
        | None -> (
            (* PWA warm boot (tier 2): restore the last persisted snapshot as a seed — tentative
               until the next live [ready] re-confirms; quiescence prunes what died while away *)
            match t.persist with
            | None -> ()
            | Some ns -> (
                match Kv.get ~ns ("sub:" ^ key) with
                | None -> ()
                | Some payload ->
                    List.iter
                      (fun (collection, docs) ->
                        try MS.seed (Live.store t.live) ~sub:st.id ~collection docs with _ -> ())
                      (Seed.decode payload);
                    Fur.set st.ready_sig true)));
        (* offline: dropped silently — the onopen handshake re-sends every live sub from t.subs *)
        t.send_if_open (Msg.encode (Msg.Sub { id = st.id; name; params; have = None }));
        st
  in
  let stopped = ref false in
  let stop () =
    if not !stopped then begin
      stopped := true;
      st.refcount <- st.refcount - 1;
      if st.refcount <= 0 then begin
        set_refusal t st None;
        Hashtbl.remove t.subs key;
        Hashtbl.remove t.by_id st.id;
        (match t.persist with Some ns -> Kv.del ~ns ("sub:" ^ key) | None -> ());
        (* offline: nothing to unsub — the server session died with the socket, and the onopen
           handshake only re-sends subs still in t.subs (this one just left) *)
        t.send_if_open (Msg.encode (Msg.Unsub { id = st.id }));
        MS.sub_stopped (Live.store t.live) st.id
      end
    end
  in
  { ready = st.ready_sig; stop }

let use_subscribe t ~name ?(params = []) () : bool Fur.signal =
  let sub = subscribe t ~name ~params () in
  Fur.on_cleanup sub.stop;
  sub.ready

(* [call_result] invokes a method and returns a signal that resolves to its outcome — [None] while
   in flight, then [Some (Ok value)] or [Some (Error (code, reason))] (e.g. a method's 403). *)
let call_result t ~name ?(params = []) () : (Bson.t, string * string) result option Fur.signal =
  let sig_ = Fur.signal None in
  ignore (send_method t ~name ~params ~random_seed:None (fun r -> Fur.set sig_ (Some r)));
  sig_

(* fire-and-forget: the data a method changes returns via the open subscription as a normal delta *)
let call t ~name ?(params = []) () = ignore (call_result t ~name ~params ())

(* the TYPED call: arguments encode through the shared method value's codec; the outcome decodes
   before it reaches the signal (a result the codec rejects surfaces as a client-decode error).
   A declared [?stub] runs IMMEDIATELY as an optimistic simulation against the client cache — the
   UI updates now; the server's [updated] reveals truth (Updated handler above). The call carries a
   randomSeed so the server's seeded handler mints the SAME insert ids as the stub (convergence). *)
let call_m t (m : ('a, 'r) Method.t) (a : 'a) : ('r, string * string) result option Fur.signal =
  let sig_ = Fur.signal None in
  let resolve r =
    Fur.set sig_
      (Some
         (match r with
         | Error e -> Error e
         | Ok v -> (
             match Sift.decode (Method.result m) v with
             | Ok r -> Ok r
             | Error es -> Error ("client-decode", Sift.errors_to_string es))))
  in
  let params = Sift.encode_args (Method.args m) a in
  (match Method.stub m with
  | None -> ignore (send_method t ~name:(Method.name m) ~params ~random_seed:None resolve)
  | Some stub ->
      let seed = Query.Id.random_id () in
      let mid =
        send_method t ~name:(Method.name m) ~params ~random_seed:(Some (Bson.String seed)) resolve
      in
      let simid = "sim:" ^ mid in
      (* a throwing stub is logged and skipped — the call still went to the server (truth) *)
      (try stub (Fennec_pulse_live.Sim.writes (Live.store t.live) ~sim:simid ~seed) a
       with e ->
         say "warn" ("fennec/method: stub failed (simulation skipped): " ^ Printexc.to_string e));
      Hashtbl.replace t.sims mid simid);
  sig_

(* SSR-only concept: the browser receives data over the live socket, not a publication registry *)
let publish ~name (_ : Bson.t list -> (string * Bson.t list) list) = ignore name

let documents t name = (Live.find [@alert "-deprecated"]) t.live name ()

(* what a raw selector asks is not known before, see [Query.Vocabulary] *)
let find t = Query.Vocabulary.whole (); (Live.find [@alert "-deprecated"]) t.live
let find_c t = Live.find_c t.live
let find_p t = Live.find_p t.live
let aggregate t = Live.aggregate t.live

(* offline affordances: the connection state and the buffered-write count, as Fur signals *)
let status t = t.status_sig
let pending_writes t = t.pending_sig
let refused t = t.refused_sig

(* wipe this client's persisted namespace (snapshots + outbox) — the identity-change hook: call it
   on logout/user-switch so one user's cache never leaks to the next *)
let purge_storage t = match t.persist with Some ns -> Kv.purge ~ns | None -> ()

(* The per-model client view: bind a collection once, then call verbs with no [client]/[collection]
   threading — Meteor's `Tasks.find(...)`. Reads only (writes go through methods, by decree). All
   reactive (Fur signals over the live cache; live in the browser, SSR-seeded server-side). *)
module Collection (M : sig
  type doc
  val collection : doc Def.t
end) = struct
  let find ?where ?sort ?skip ?limit () = find_c (default ()) M.collection ?where ?sort ?skip ?limit ()
  let project p ?where ?sort ?skip ?limit () = find_p (default ()) M.collection p ?where ?sort ?skip ?limit ()
end

let read_now t = Live.read_now t.live

(* CLIENT collection-write backend for METHOD OPTIMISTIC SLOTS. A method's [optimistic] calls
   the same model verbs the handler does (Task.create …); on the client those resolve to [Coll_writer],
   which while a stub runs has the call's sim bound (via [Coll_writer.with_sim] — the ppx wraps the slot
   in it). So [create] predicts via [Sim.insert_t] (instant UI; the id mints from the seed and converges
   on the server's reveal); save/delete predict the same way. READS ([find_one]/[where]/[all]/[count])
   answer from the local cache — inside a slot that includes the slot's own predicted writes, so "read
   the room, bump it" predicts exactly as the server body runs it (Meteor's stubs read minimongo). Outside
   a slot a read is a plain one-shot cache read, like Meteor's client [findOne]. Installed at module
   init, before any [call] runs a stub. *)
let () =
  Coll_writer.install
    {
      Coll_writer.create =
        (fun def v ->
          match Coll_writer.current_sim () with
          | Some w -> Fennec_pulse_live.Sim.insert_t w def v
          | None -> failwith "Fennec: a collection write ran on the client outside a method's optimistic slot");
      save =
        (fun def v ->
          match Coll_writer.current_sim () with
          | Some w -> Fennec_pulse_live.Sim.save_t w def v
          | None -> failwith "Fennec: a collection write ran on the client outside a method's optimistic slot");
      delete =
        (fun def v ->
          match Coll_writer.current_sim () with
          | Some w -> Fennec_pulse_live.Sim.remove_t w def v
          | None -> failwith "Fennec: a collection write ran on the client outside a method's optimistic slot");
      read =
        (fun def (q : Coll_writer.query) ->
          read_now (default ()) def ~where:q.where ?sort:q.sort ?skip:q.skip ?limit:q.limit ());
      count = (fun def where -> List.length (read_now (default ()) def ~where ()));
    }
