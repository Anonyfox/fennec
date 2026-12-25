open Fur

module Fake = struct
  (* [tag = None] models a text node, [Some t] an element — so the fake backend can answer the
     hydration-validation queries ([node_tag]/[is_text]) the way the real DOM does. *)
  type node = { mutable text : string; mutable attrs : (string * string) list;
                mutable kids : node list; mutable par : node option; tag : string option; svg : bool }
  let mk () = { text = ""; attrs = []; kids = []; par = None; tag = None; svg = false }
  let create_text s = let n = mk () in n.text <- s; n
  let create_element t = { (mk ()) with tag = Some t }
  let create_svg_element t = { (mk ()) with tag = Some t; svg = true }
  let svg_parent n = n.svg && n.tag <> Some "foreignObject"
  let get_text n = n.text
  let set_text n s = n.text <- s
  let get_attr n k = List.assoc_opt k n.attrs
  let set_attr n k v = n.attrs <- (k, v) :: List.remove_assoc k n.attrs
  let remove_attr n k = n.attrs <- List.remove_assoc k n.attrs
  let set_prop n k v = set_attr n k v
  let get_prop n k = Option.value ~default:"" (get_attr n k)
  let detach c = match c.par with Some p -> p.kids <- List.filter (fun x -> x != c) p.kids; c.par <- None | None -> ()
  (* test instrumentation: count true MOVES (repositioning a node already under [p]) separately
     from fresh inserts, so a test can assert keyed reconciliation moves only displaced rows.
     [already_under p c] uses physical node equality — NOT [c.par == Some p], which would compare
     freshly-boxed options and never match. *)
  let moves = ref 0
  let reset_moves () = moves := 0
  let already_under p c = match c.par with Some par -> par == p | None -> false
  let append p c = (if already_under p c then incr moves); detach c; p.kids <- p.kids @ [ c ]; c.par <- Some p
  let insert_before p c r =
    if already_under p c then incr moves;
    detach c;
    (match r with
     | None -> p.kids <- p.kids @ [ c ]
     | Some r ->
       p.kids <- List.concat_map (fun x -> if x == r then [ c; r ] else [ x ]) p.kids);
    c.par <- Some p
  let remove _ c = detach c
  let replace p nw od = detach nw;
    p.kids <- List.concat_map (fun x -> if x == od then [ nw ] else [ x ]) p.kids;
    nw.par <- Some p; od.par <- None
  let parent n = n.par
  let listen _ _ _ = ()
  let child n i = List.nth_opt n.kids i
  let first_child n = match n.kids with x :: _ -> Some x | [] -> None
  let node_tag n = Option.map String.lowercase_ascii n.tag
  let is_text n = n.tag = None
end

module D = Reconcile (Fake)

let texts_ ul = String.concat "," (List.map (fun li -> match li.Fake.kids with t :: _ -> t.Fake.text | [] -> "") ul.Fake.kids)

let%test_unit "keyed initial" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let ul () = List.hd root.Fake.kids in
  Hunt_unit.check_eq "keyed initial" ~expected:"1,2,3" ~got:(texts_ (ul ()))

let%test "svg: everything inside <svg> is created in the SVG namespace, HTML again inside <foreignObject>" =
  let root = Fake.create_element "" in
  let render () =
    h "div" []
      [ h "svg" [ attr "viewBox" "0 0 10 10" ]
          [ h "g" [] [ h "rect" [ attr "width" "4" ] [] ];
            h "foreignObject" [] [ h "p" [] [ text "label" ] ] ];
        h "p" [] [ text "after" ] ]
  in
  let _ = D.mount_root root render in
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with
  | [ svg; after ] -> (
    match svg.Fake.kids with
    | [ g; fo ] ->
      svg.Fake.svg && g.Fake.svg && (List.hd g.Fake.kids).Fake.svg && fo.Fake.svg
      && (not (List.hd fo.Fake.kids).Fake.svg) && (not div.Fake.svg) && not after.Fake.svg
    | _ -> false)
  | _ -> false

let%test "svg: a bar added by a re-render — inside a component — is still SVG" =
  let bars = signal [ 1 ] in
  let bar_comp n = comp ~cid:"bar" ~key:(string_of_int n) (fun () () -> h "rect" [ attr "height" (string_of_int n) ] []) in
  let chart = comp ~cid:"chart" (fun () () -> h "svg" [] (List.map bar_comp (get bars))) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root (fun () -> h "div" [] [ chart ]) in
  flush_sync (fun () -> set bars [ 1; 2; 3 ]);
  let svg = List.hd (List.hd root.Fake.kids).Fake.kids in
  List.length svg.Fake.kids = 3 && List.for_all (fun (r : Fake.node) -> r.Fake.svg && r.Fake.tag = Some "rect") svg.Fake.kids

let%test_unit "keyed reorder" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ];
  Hunt_unit.check_eq "keyed reorder" ~expected:"3,1,2" ~got:(texts_ (List.hd root.Fake.kids))

let%test_unit "keyed remove" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ];
  Hunt_unit.check_eq "keyed remove" ~expected:"3,2" ~got:(texts_ (List.hd root.Fake.kids))

let%test_unit "keyed add" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  Hunt_unit.check_eq "keyed add" ~expected:"3,2,4" ~got:(texts_ (List.hd root.Fake.kids))

let%test "no orphans after diff" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  List.length (List.hd root.Fake.kids).Fake.kids = 3

(* an UNKEYED sibling of a keyed child (a sidebar beside a keyed room panel) keeps its one mounted
   self across parent re-renders — it used to be re-created each render with the old copy left in
   the DOM, growing a duplicate per render — and its setup runs once *)
let%test "an unkeyed sibling of a keyed child is patched in place, never duplicated" =
  let room = signal "a" and tick = signal 0 in
  let setups = ref 0 in
  let side = comp ~cid:"side" (fun () -> incr setups; fun () -> h "nav" [] [ text "side" ]) in
  let render () =
    ignore (get tick);
    let r = get room in
    h "div" [] [ side; h "p" [] [ text "static" ]; h ~key:r "section" [] [ text r ] ]
  in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set tick 1; set tick 2; set room "b"; set tick 3;
  let div = List.hd root.Fake.kids in
  List.length div.Fake.kids = 3 && !setups = 1
  && List.map (fun k -> k.Fake.tag) div.Fake.kids = [ Some "nav"; Some "p"; Some "section" ]
  && texts_ div = "side,static,b"

(* the STALE-msub regression: a component's re-render can REPLACE its root node (a Text -> Elem
   shape change goes through reconcile's swap arm); the enclosing mcomp.msub must track that, because
   the PARENT later locates the comp by [mnode] (= msub). Pre-fix, msub kept the ORIGINAL node, so
   replacing the comp after a shape-swap targeted detached DOM and corrupted the parent's children. *)
let%test "a comp whose root changed shape is still replaceable by its parent (msub tracks re-renders)" =
  let flip = signal false in
  let show = signal true in
  let inner = comp ~cid:"shape" (fun () -> fun () -> if get flip then h "span" [] [ text "b" ] else text "a") in
  let render () = h "div" [] [ (if get show then inner else text "z") ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set flip true (* the comp's own effect swaps its root Text -> Elem (span) *);
  set show false (* the parent replaces the comp — must target the CURRENT node, not the stale one *);
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with [ only ] -> only.Fake.tag = None && only.Fake.text = "z" | _ -> false

(* a keyed list renderer + a model signal, with a helper that re-renders and reports how many
   already-attached nodes were repositioned. Pre-fix [keyed] re-appended EVERY child on any update
   (N moves to shuffle one row); now only displaced nodes move. *)
let keyed_move_count initial next =
  let model = signal initial in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  Fake.reset_moves ();
  set model next;                         (* native: synchronous reconcile *)
  let order = texts_ (List.hd root.Fake.kids) in
  (!Fake.moves, order)

(* rotate one element to the front of 3: only that element moves (the other two are the LIS). *)
let%test "keyed reorder [1;2;3]->[3;1;2] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 1; 2 ] in
  moves = 1 && order = "3,1,2"

(* move one element out of a run of 5: displacement is 1, not 5. *)
let%test "keyed reorder [1;2;3;4;5]->[1;2;5;3;4] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 1; 2; 5; 3; 4 ] in
  moves = 1 && order = "1,2,5,3,4"

(* re-rendering the SAME order must move nothing (no append-storm on a no-op update). *)
let%test "keyed same order performs 0 moves" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 1; 2; 3; 4 ] in
  moves = 0 && order = "1,2,3,4"

(* a full reversal of 4 has an LIS of length 1, so the minimal move count is n-1 = 3 — and the
   result is still correct. (This is the worst case; it must not exceed n-1.) *)
let%test "keyed reversal [1;2;3;4]->[4;3;2;1] performs n-1 moves, correctly" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 4; 3; 2; 1 ] in
  moves = 3 && order = "4,3,2,1"

(* a swap of the two ends keeps the middle in place: [1;2;3;4;5]->[5;2;3;4;1]. The LIS is the
   middle run 2,3,4, so only the two ends move (2 moves), not 5. *)
let%test "keyed end-swap moves only the two ends" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 5; 2; 3; 4; 1 ] in
  moves = 2 && order = "5,2,3,4,1"

(* a FRESH node inserted in the middle is placed correctly (insert_before with a ref node), and
   the surrounding kept nodes don't move — the original code only ever appended, so mid-insert is
   the path most prone to mis-positioning. *)
let%test "keyed mid-insert positions the new node without moving the kept ones" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 1; 9; 2; 3 ] in
  moves = 0 && order = "1,9,2,3"

(* combined: prepend a new node AND rotate — [1;2;3]->[3;0;1;2]: 0 is fresh, 3 moves to front,
   1 and 2 stay (the LIS). Order correct, only the rotated node counts as a move. *)
let%test "keyed insert + reorder together" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 0; 1; 2 ] in
  moves = 1 && order = "3,0,1,2"

let%test_unit "text patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  let ptext () = match (List.hd r2.Fake.kids).Fake.kids with x :: _ -> x.Fake.text | [] -> "" in
  Hunt_unit.check_eq "text patched in place" ~expected:"b" ~got:(ptext ())

let%test_unit "attr patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  Hunt_unit.check_eq "attr patched in place"
    ~expected:"b" ~got:(Option.value ~default:"" (List.assoc_opt "data-x" (List.hd r2.Fake.kids).Fake.attrs))

(* on_mount OWNER SCOPE (the leak regression): a [watch] started inside on_mount — the documented
   place to subscribe — must register its disposer on the OWNING component, so it is torn down on
   that component's unmount, not leaked for the page's life. We mount a comp whose on_mount watches
   a shared signal, flush mounts, then unmount the root: the signal's subscriber count must return to
   baseline. Pre-fix, flush_mounts ran the callback under the root cleanups, so the watch's disposer
   landed on the root and the subscription survived the comp's unmount. *)
let%test "on_mount watch is scoped to its component and disposes on unmount" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let comp_v = comp ~cid:"mounter" (fun () ->
      on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
      fun () -> text "x") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
  flush_mounts ();
  let after_mount = List.length (Atomic.get s.subs) in
  dispose_root ();
  let after_unmount = List.length (Atomic.get s.subs) in
  is_browser := saved_browser;
  after_mount = base + 1 && after_unmount = base

(* …and no accumulation across many mount/unmount cycles (the unbounded-over-row-churn shape): each
   cycle's watch must come and go, so the subscriber count is flat, not climbing by one per cycle. *)
let%test "on_mount watch does not accumulate across N mount/unmount cycles" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let cycle () =
    let comp_v = comp ~cid:"mounter" (fun () ->
        on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
        fun () -> text "x") in
    let root = Fake.create_element "" in
    let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
    flush_mounts ();
    dispose_root ()
  in
  for _ = 1 to 50 do cycle () done;
  is_browser := saved_browser;
  List.length (Atomic.get s.subs) = base

(* a component that mounts through a RE-RENDER after boot (signed in → the room view replaces the join
   form) gets its on_mount in that same flush — pre-fix it sat in the queue until the next navigation,
   so a mount-time heartbeat/subscription/focus silently never happened. *)
let%test "after boot, a component mounted by a re-render runs its on_mount in that flush" =
  let saved_browser = !is_browser in
  is_browser := true;
  let shown = signal false and ran = ref 0 in
  let child = comp ~cid:"late" (fun () -> on_mount (fun () -> incr ran); fun () -> text "in") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> if get shown then child else text "out") in
  flush_mounts ();                                (* the boot *)
  let before = !ran in
  flush_sync (fun () -> set shown true);          (* a later re-render mounts the child *)
  let after = !ran in
  dispose_root ();
  is_browser := saved_browser;
  before = 0 && after = 1

(* K writes in ONE batch (= one handler turn) re-render a subscribing component exactly ONCE,
   not K times. We count renders via the reconcile render thunk over the Fake backend. *)
let%test "K writes in one batch render the subscriber once" =
  let n = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get n)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> for i = 1 to 20 do set n i done);
  let one_batch = !renders - after_mount in
  one_batch = 1 && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "20" | [] -> false)

(* diamond de-dup: two signals both feed one component; setting BOTH in a batch re-renders the
   component ONCE (the shared reaction is marked once, not once per path). *)
let%test "diamond: two signals into one component, both set in a batch, render once" =
  let a = signal 0 and b = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get a + get b)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> set a 1; set b 1);
  !renders - after_mount = 1
  && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "2" | [] -> false)

(* helper: a Fake DOM element with the given tag, parented under a fresh container, as if SSR
   emitted it — the adoptee hydrate will be handed *)
let drifted_container child = let c = Fake.create_element "root" in Fake.append c child; c

(* a <div> vnode hydrating against an SSR <span> must NOT adopt the span and then patch the wrong
   node — it creates the div fresh and swaps it in. Pre-fix, hydrate adopted childNodes[i] with no
   tag check, so the live node would be a <span> wearing div attributes. *)
let%test "hydrate recovers from element tag drift (div vnode vs span dom)" =
  let container = drifted_container (Fake.create_element "span") in
  let _ = D.mount_root container (fun () -> h "div" [ attr "id" "x" ] [ text "hi" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "div" && List.assoc_opt "id" only.Fake.attrs = Some "x"
   | _ -> false)

(* a text vnode hydrating against an SSR element must recover to a real text node (not adopt the
   element and call set_text on it). *)
let%test "hydrate recovers from text-vs-element drift" =
  let container = drifted_container (Fake.create_element "p") in
  let _ = D.mount_root container (fun () -> text "plain") in
  (match container.Fake.kids with
   | [ only ] -> Fake.is_text only && only.Fake.text = "plain"
   | _ -> false)

(* an element vnode hydrating against an SSR text node likewise recovers to a real element. *)
let%test "hydrate recovers from element-vs-text drift" =
  let container = drifted_container (Fake.create_text "stray") in
  let _ = D.mount_root container (fun () -> h "section" [] [ text "ok" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "section"
   | _ -> false)

(* a correct outer shell with a DRIFTED nested child: the parent is adopted in place, only the
   wrong child is recovered locally — drift recovery is surgical, not a whole-subtree teardown. *)
let%test "hydrate recovers a drifted nested child while keeping the matching parent" =
  let inner_wrong = Fake.create_element "b" in
  let outer = Fake.create_element "ul" in
  Fake.append outer inner_wrong;
  let container = drifted_container outer in
  let adopted_outer = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "ul" [] [ h "li" [] [ text "1" ] ]) in
  let outer' = List.hd container.Fake.kids in
  (* same parent node object adopted (identity preserved), but its child is now an <li>, not <b> *)
  outer' == adopted_outer && outer'.Fake.tag = Some "ul"
  && (match outer'.Fake.kids with [ li ] -> li.Fake.tag = Some "li" | _ -> false)

(* a MATCHING shell still adopts in place (no needless re-create): the same node object is reused,
   its text patched — the drift guard must not regress the happy path. *)
let%test "hydrate still adopts a matching node in place" =
  let p = Fake.create_element "p" in
  Fake.append p (Fake.create_text "old");
  let container = drifted_container p in
  let adopted = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "p" [] [ text "old" ]) in
  let p' = List.hd container.Fake.kids in
  p' == adopted && p'.Fake.tag = Some "p"
