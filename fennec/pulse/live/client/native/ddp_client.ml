(* Native / SSR side of the DDP client. There is no WebSocket on the server, so this is the SSR
   reactive: [publish] registers a publication's initial-document fetcher (server-side); during the
   SSR render a component's [subscribe]/[use_subscribe] runs it, seeds the per-render store (so
   [find] renders the real data, not []) AND embeds the docs via Fur's seed <script> — so the
   browser hydrates flicker-free, then its live subscription re-confirms + streams. A fetch that
   can't run synchronously (e.g. a real-mongo query, which needs Eio) degrades to a loading client
   (ready stays false; the browser fills in after hydration). *)

module MS = Fennec_pulse_live.Merge_store
module Live = Fennec_pulse_live.Live
module Seed = Fennec_pulse_live.Seed

(* [sent]: of which collections this page has got anything, or was told that there is nothing *)
type t = { live : Live.t; sent : (string, unit) Hashtbl.t }
type subscription = { ready : bool Fur.signal; stop : unit -> unit }

(* SSR publication registry: name → its current documents. Populated on the server by [publish],
   read during the SSR render by [subscribe]. *)
let _pubs : (string, Bson.t list -> (string * Bson.t list) list) Hashtbl.t = Hashtbl.create 8
let publish ~name f = Hashtbl.replace _pubs name f
let seed_key name params = "ddp:" ^ Publication.key name params

(* the ambient default — on the server (SSR) the "connection" is a seeded Live store; the per-model
   Collection views read through it exactly as the browser does, so component source is identical.
   ONE STORE PER RENDER (a Fur.Per_render): publications seed it as the signed-in viewer, so a store shared
   between renders would hand one person's rows to another's page. Each request starts empty and holds
   only what its own subscriptions seeded. *)
let store : t Fur.Per_render.key = Fur.Per_render.key ()
let fresh () = let t = { live = Live.create (); sent = Hashtbl.create 4 } in Fur.Per_render.set store t; t
let default () = match Fur.Per_render.get store with Some t -> t | None -> fresh ()
let default_opt () = Fur.Per_render.get store

let connect ?path ?persist ?chrome () =
  ignore (path, persist, chrome);
  fresh ()

(* SSR has no socket / reconnect loop, so tearing down is a no-op *)
let close (_ : t) = ()

(* persistence is a browser concern; nothing to purge server-side *)
let purge_storage (_ : t) = ()

(* SSR assumes connectivity for the first paint (no offline banner flash server-side) *)
let status (_ : t) : [ `Connected | `Connecting | `Waiting ] Fur.signal = Fur.signal `Connected
let pending_writes (_ : t) : int Fur.signal = Fur.signal 0

(* the server's log has what failed here; the browser asks again, and is told *)
let refused (_ : t) : (string * (string * string)) list Fur.signal = Fur.signal []

(* the subscriptions whose documents this render has, and in which store: every component that subscribes asks, and
   every pass of the render again, and the database once *)
let fetched : (string, Live.t) Hashtbl.t Fur.Per_render.key = Fur.Per_render.key ()

let subscribe t ~name ?(params = []) () : subscription =
  let sub = Publication.key name params in
  let fetched = Fur.Per_render.get_or fetched (fun () -> Hashtbl.create 4) in
  let ready =
    match Hashtbl.find_opt fetched sub, Hashtbl.find_opt _pubs name with
    | Some live, _ when live == t.live -> true
    | _, None -> false (* no SSR publication registered — the browser fills in after hydration *)
    | _, Some f -> (
      (* a publication that says its record isn't there for this caller makes the page a 404 *)
      match (try Some (Drawing.aside (fun () -> f params)) with Fur.Missing as e -> raise e | e when !Rpc.answering <> None -> raise e | _ -> None) with
      | None -> false (* the fetch couldn't run synchronously (e.g. real mongo) — degrade to loading *)
      | Some groups ->
        List.iter (fun (collection, docs) -> Hashtbl.replace t.sent collection (); MS.seed (Live.store t.live) ~sub ~collection docs) groups;
        (* embed for the browser's flicker-free hydration — each collection's docs ride in the Seed
           payload as a {c;d} group, so the client installs each under its real collection *)
        Fur.Data.put_seed (seed_key name params) (Seed.encode groups);
        Hashtbl.replace fetched sub t.live;
        true)
  in
  { ready = Fur.signal ready; stop = (fun () -> ()) }

let use_subscribe t ~name ?(params = []) () = (subscribe t ~name ~params ()).ready
let call _ ~name ?(params = []) () = ignore (name, params)

(* SSR has no socket, so a method never resolves here — the signal stays [None] (pending) *)
let call_result _ ~name ?(params = []) () : (Bson.t, string * string) result option Fur.signal =
  ignore (name, params);
  Fur.signal None

(* the same: a page that is drawn sends nothing. In a test of the server a call is one *)
let call_m _ (m : ('a, 'r) Method.t) (a : 'a) :
    ('r, string * string) result option Fur.signal =
  match !Rpc.answering with
  | None -> Fur.signal None
  | Some answer -> (
    match Sift.decode (Method.result m) (answer (Method.name m) (Sift.encode_args (Method.args m) a)) with
    | Ok result -> Fur.signal (Some (Ok result))
    | Error why -> failwith (Method.name m ^ ": what it returns does not read as its type says: " ^ Sift.errors_to_string why))

let told_of : string list Atomic.t = Atomic.make []

let read_now t def ?where ?sort ?skip ?limit () =
  let name = Def.name def in
  if not (Hashtbl.mem t.sent name || List.mem name (Atomic.get told_of)) then begin
    Atomic.set told_of (name :: Atomic.get told_of);
    prerr_endline
      ("fennec: a component of a live page read the collection `" ^ name
     ^ "`, of which the page has subscribed to nothing, so nothing was there. Watch it with a file of web/publications/, as in Cards_of_board.live ~board, or read it in the `load` of a page")
  end;
  Live.read_now t.live def ?where ?sort ?skip ?limit ()

let documents t name = Live.find t.live name ()

(* what a raw selector asks is not known before, see [Query.Vocabulary] *)
let find t = Query.Vocabulary.whole (); Live.find t.live
let find_c t = Live.find_c t.live
let find_p t = Live.find_p t.live
let aggregate t = Live.aggregate t.live

module Collection (M : sig
  type doc
  val collection : doc Def.t
end) = struct
  let find ?where ?sort ?skip ?limit () = find_c (default ()) M.collection ?where ?sort ?skip ?limit ()
  let project p ?where ?sort ?skip ?limit () = find_p (default ()) M.collection p ?where ?sort ?skip ?limit ()
end
