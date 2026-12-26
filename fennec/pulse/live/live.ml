(* The Fur binding over the merge store: a reactive [find] whose signal recomputes whenever the
   merged collection changes. Pure over Fur's isomorphic signals → runs native (tests/SSR) and in
   the browser. The DDP WebSocket client + [subscribe] (which feed the store) are a later
   js_of_ocaml addition; here [find] is the read side, driven by whatever feeds the store. *)

type t = {
  store : Merge_store.t;
  vlock : Mutex.t; (* guards [versions] — an SSR-shared client may be read from several domains *)
  versions : (string, int Fur.signal) Hashtbl.t;
  warned : (string, unit) Hashtbl.t;
      (* malformed-doc ids already logged. PER INSTANCE (was a process global, which leaked across
         tenants — one client's warning suppressed another's) and BOUNDED (reset when full) so a
         long-lived SSR process seeing many distinct bad ids can't grow it without limit. *)
}

let create () =
  { store = Merge_store.create (); vlock = Mutex.create (); versions = Hashtbl.create 8; warned = Hashtbl.create 16 }

(* log a malformed-doc skip at most once per id, bounding the set *)
let warned_cap = 4096

let warn_once t key msg =
  if not (Hashtbl.mem t.warned key) then begin
    if Hashtbl.length t.warned >= warned_cap then Hashtbl.reset t.warned;
    Hashtbl.replace t.warned key ();
    prerr_endline msg
  end
let store t = t.store

(* The recompute SCHEDULER: how a store change reaches the Fur signals. Default = immediate (native,
   SSR, tests — synchronous semantics unchanged). The browser client installs a frame-batched
   scheduler (requestAnimationFrame, raced against a short timer so a hidden/occluded page — where
   browsers pause rAF — still applies its data), so a BURST of deltas — a subscription replay, a reconnect
   resync, a hot feed — costs ONE recompute/re-render per collection per frame instead of one per
   delta. The per-signal [pending] flag dedups within a batch window. *)
let _scheduler : ((unit -> unit) -> unit) ref = ref (fun k -> k ())
let set_scheduler f = _scheduler := f

(* one shared Fur signal per collection, bumped from the merge store's change listener. The lock
   covers only the table find-or-create (signal updates arrive via the store's fire, outside it). *)
let version_signal t name =
  Mutex.lock t.vlock;
  let s =
    match Hashtbl.find_opt t.versions name with
    | Some s -> s
    | None ->
        let s = Fur.signal (Merge_store.version t.store name) in
        let pending = ref false in
        let (_ : int) =
          Merge_store.on_change t.store name (fun () ->
              if not !pending then begin
                pending := true;
                !_scheduler (fun () ->
                    pending := false;
                    Fur.set s (Merge_store.version t.store name))
              end)
        in
        Hashtbl.replace t.versions name s;
        s
  in
  Mutex.unlock t.vlock;
  s

let find t name ?selector ?sort ?skip ?limit ?fields () : Bson.t list Fur.signal =
  let v = version_signal t name in
  let snap () = Array.to_list (Merge_store.fetch t.store name ?selector ?sort ?skip ?limit ?fields ()) in
  let result = Fur.signal [] in
  (* re-fetch whenever the collection version changes; the watch runs once now to populate, and is
     torn down on the enclosing component's cleanup *)
  let stop = Fur.watch (fun () -> ignore (Fur.get v); Fur.set result (snap ())) in
  Fur.on_cleanup stop;
  result

(* ── Fur binding ── *)
let%test "Live.find signal recomputes reactively as the store changes" =
  let lv = create () in
  let result = find lv "items" () in
  let empty = List.length (Fur.peek result) = 0 in
  Merge_store.added (store lv) ~sub:"a" ~collection:"items" ~id:"1" ~fields:[ ("n", Bson.int 1) ];
  let one_doc = match Fur.peek result with [ d ] -> Bson.get d "n" = Some (Bson.Int 1) | _ -> false in
  Merge_store.added (store lv) ~sub:"a" ~collection:"items" ~id:"2" ~fields:[ ("n", Bson.int 2) ];
  empty && one_doc && List.length (Fur.peek result) = 2

(* ── B1: the recompute scheduler — a delta burst coalesces to one recompute per batch window ── *)
let%test "scheduler: a 5-delta burst is ONE coalesced recompute under a batched scheduler" =
  let queue = ref [] in
  set_scheduler (fun k -> queue := k :: !queue);
  let lv = create () in
  let sig_ = find lv "c" () in
  let recomputes = ref (-1) in
  let stop = Fur.watch (fun () -> ignore (Fur.get sig_); incr recomputes) in
  for k = 1 to 5 do
    Merge_store.added (store lv) ~sub:"a" ~collection:"c" ~id:(string_of_int k) ~fields:[ ("v", Bson.int k) ]
  done;
  let during = !recomputes = 0 (* nothing recomputed yet: all five deltas pended one thunk *) in
  let batched = List.length !queue = 1 in
  List.iter (fun k -> k ()) !queue;
  let after = !recomputes >= 1 && List.length (Fur.get sig_) = 5 in
  stop ();
  set_scheduler (fun k -> k ());
  during && batched && after

(* ---- the typed reads ---- *)

(* the fields of a document that a selector or an order names *)
let rec named = function
  | Bson.Document clauses ->
      List.concat_map
        (fun (name, value) -> if String.starts_with ~prefix:"$" name then named value else [ List.hd (String.split_on_char '.' name) ])
        clauses
  | Bson.Array parts -> List.concat_map named parts
  | _ -> []

(* a publication with [~fields] sends a part of each document. Whoever sorts or filters by something else gets no error, only
   the wrong rows, so that is said: of a field that each document of the model has, and this one has not *)
let tell_unsent t def ~asked document =
  let is_required field =
    match Sift.view (Def.codec def) with
    | V_obj members -> List.exists (fun (name, required, _) -> name = field && required) members
    | _ -> false
  in
  List.iter
    (fun field ->
      if Bson.get document field = None && is_required field then
        warn_once t (Def.name def ^ " by " ^ field)
          (String.concat "" [ "fennec: "; Def.name def; " are sorted or filtered by "; field; ", which their publication does not send. Add it to its ~fields" ]))
    asked

(* a read of the cache, to be done again and again. A document that [decode] does not take is skipped, so that a page never
   crashes on foreign garbage or a legacy document, and said once *)
let read t def ~decode ?(where = []) ?sort ?skip ?limit () =
  let name = Def.name def in
  let selector = match Filter.all where with [] -> None | q -> Some (Filter.to_bson q) in
  let sort = Option.map Sort.to_bson sort in
  let unsure = ref (List.filter_map Fun.id [ selector; sort ] |> List.concat_map named) in
  let skip_malformed document errors =
    let key = name ^ ":" ^ match Bson.get document "_id" with Some (Bson.String s) -> s | _ -> "?" in
    let hint = if List.for_all (fun (e : Sift.error) -> e.code = "required") errors then ". Does its publication send only some ~fields?" else "" in
    warn_once t key (String.concat "" [ "fennec: a document is skipped, "; key; ": "; Sift.errors_to_string errors; hint ])
  in
  fun () ->
    if !unsure <> [] then
      Array.iter (fun first -> tell_unsent t def ~asked:!unsure first; unsure := []) (Merge_store.fetch t.store name ~limit:1 ());
    Merge_store.fetch t.store name ?selector ?sort ?skip ?limit ()
    |> Array.to_seq
    |> Seq.filter_map (fun document ->
           match decode document with
           | Ok v -> Some v
           | Error errors -> skip_malformed document errors; None)
    |> List.of_seq

(* the read as a signal, read anew when the collection changes *)
let live t def read =
  let v = version_signal t (Def.name def) in
  let result = Fur.signal [] in
  let stop = Fur.watch (fun () -> ignore (Fur.get v); Fur.set result (read ())) in
  Fur.on_cleanup stop;
  result

let find_c t def ?where ?sort ?skip ?limit () = live t def (read t def ~decode:(Sift.decode (Def.codec def)) ?where ?sort ?skip ?limit ())
let find_p t def p ?where ?sort ?skip ?limit () = live t def (read t def ~decode:(Projection.decode p) ?where ?sort ?skip ?limit ())

(* ONCE and not reactive — what a method's optimistic slot (or a one-shot client read) sees: the cache as it stands, the
   slot's own predicted writes included *)
let read_now t def ?where ?sort ?skip ?limit () = read t def ~decode:(Sift.decode (Def.codec def)) ?where ?sort ?skip ?limit () ()

(* the foreign collections a pipeline reads via $lookup.from / $unionWith — so [aggregate]'s signal
   recomputes when one of THEM changes too, not just the primary collection (else a join goes stale) *)
let foreign_collections (pipeline : Bson.t list) : string list =
  List.filter_map
    (fun stage ->
      match stage with
      | Bson.Document [ ("$lookup", Bson.Document spec) ] -> (
          match List.assoc_opt "from" spec with Some (Bson.String f) -> Some f | _ -> None)
      | Bson.Document [ ("$unionWith", Bson.String f) ] -> Some f
      | Bson.Document [ ("$unionWith", Bson.Document spec) ] -> (
          match List.assoc_opt "coll" spec with Some (Bson.String f) -> Some f | _ -> None)
      | _ -> None)
    pipeline

let aggregate t name (pipeline : Bson.t list) : Bson.t list Fur.signal =
  let primary = version_signal t name in
  let foreigns = List.map (version_signal t) (foreign_collections pipeline) in
  let snap () = Array.to_list (Merge_store.aggregate t.store name pipeline) in
  let result = Fur.signal [] in
  (* recompute when the primary OR any referenced foreign ($lookup/$unionWith) collection changes *)
  let stop =
    Fur.watch (fun () ->
        ignore (Fur.get primary);
        List.iter (fun v -> ignore (Fur.get v)) foreigns;
        Fur.set result (snap ()))
  in
  Fur.on_cleanup stop;
  result

let%test "Live.aggregate recomputes reactively as the primary collection changes" =
  let lv = create () in
  let r = aggregate lv "nums" [ Bson.doc [ ("$match", Bson.doc []) ] ] in
  let before = List.length (Fur.peek r) in
  Merge_store.added (store lv) ~sub:"a" ~collection:"nums" ~id:"1" ~fields:[ ("v", Bson.int 1) ];
  before = 0 && List.length (Fur.peek r) = 1

(* the same, over a live read (a list) *)
let%fixture only = function [ doc ] -> Some doc | _ -> None

let%test "Live.aggregate recomputes when a FOREIGN $lookup collection changes (not just the primary)" =
  let lv = create () in
  Merge_store.added (store lv) ~sub:"a" ~collection:"orders" ~id:"o1" ~fields:[ ("cust", Bson.str "c1") ];
  let r =
    aggregate lv "orders"
      [ Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "customers"); ("localField", Bson.str "cust");
                                    ("foreignField", Bson.str "_id"); ("as", Bson.str "c") ]) ] ]
  in
  let before = match only (Fur.peek r) with Some row -> Bson.get row "c" = Some (Bson.Array []) | None -> false in
  (* a change to the FOREIGN collection must retrigger the join *)
  Merge_store.added (store lv) ~sub:"a" ~collection:"customers" ~id:"c1" ~fields:[ ("name", Bson.str "Ada") ];
  let after =
    match only (Fur.peek r) with
    | Some row -> ( match Bson.get row "c" with Some (Bson.Array [ cust ]) -> Bson.get cust "name" = Some (Bson.String "Ada") | _ -> false)
    | None -> false
  in
  before && after
