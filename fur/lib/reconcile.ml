(* The create / hydrate / keyed-diff algorithm, parameterized over a
   DOM BACKEND. The browser instantiates it with js_of_ocaml; tests instantiate it
   with an in-memory fake — so the subtlest code (keyed reconciliation, hydration
   adoption + recovery) is unit-testable in milliseconds, and the algorithm itself is
   platform-agnostic. *)

open Reactive
open Markup
open Props

module type BACKEND = sig
  type node
  val create_text : string -> node
  val create_element : string -> node
  (* an element in the SVG namespace ([<svg>] and everything drawn inside it): a DOM element made by the
     plain [create_element] would be an unknown HTML element that draws nothing *)
  val create_svg_element : string -> node
  (* do [node]'s children belong to the SVG namespace? (an SVG element other than [<foreignObject>],
     whose children are HTML again) — where a re-render that starts at an existing node learns it *)
  val svg_parent : node -> bool
  val get_text : node -> string
  val set_text : node -> string -> unit
  val get_attr : node -> string -> string option
  val set_attr : node -> string -> string -> unit
  val remove_attr : node -> string -> unit
  val set_prop : node -> string -> string -> unit   (* value/checked as live property *)
  val get_prop : node -> string -> string
  val append : node -> node -> unit                 (* parent child *)
  (* insert [child] before [ref] under [parent]; [ref = None] appends. The DOM insertBefore — the
     minimal-move primitive keyed reconciliation needs to reorder without re-appending every node. *)
  val insert_before : node -> node -> node option -> unit
  val remove : node -> node -> unit                 (* parent child *)
  val replace : node -> node -> node -> unit        (* parent new old *)
  val parent : node -> node option
  val listen : node -> string -> (unit -> unit) ref -> unit  (* attach a handler over the ref *)
  val child : node -> int -> node option            (* nth child (hydration) *)
  val first_child : node -> node option
  (* hydration validation: the kind of an adopted SSR node, so hydrate can detect SSR/CSR drift
     instead of blindly adopting the wrong node. [node_tag] is the element's tag name LOWERCASED
     ([Some "div"]), or [None] for a non-element (text/comment); [is_text] is true for a text node. *)
  val node_tag : node -> string option
  val is_text : node -> bool
end

(* Longest-increasing-subsequence mask for keyed reconciliation (the Vue3/Inferno trick). Given
   [old_idx], where [old_idx.(i)] is the previous position of the i-th new child (or [-1] for a
   freshly-created child that has no previous position), return a boolean array marking the indices
   that form a longest increasing run of the kept items' old positions. Those nodes are already in
   the correct relative order and can stay put; every other node is moved into place. O(n log n).
   [-1] entries are never part of the sequence (new nodes always need inserting). *)
let lis_mask (old_idx : int array) : bool array =
  let n = Array.length old_idx in
  let mask = Array.make n false in
  (* [tails.(len)] = index (into old_idx) of the smallest tail of an increasing subseq of length
     len+1; [prev] = predecessor links to reconstruct the chain. *)
  let tails = Array.make n 0 in
  let prev = Array.make n (-1) in
  let len = ref 0 in
  for i = 0 to n - 1 do
    if old_idx.(i) >= 0 then begin
      (* binary search for the first tail whose value >= old_idx.(i) (strictly-increasing LIS) *)
      let lo = ref 0 and hi = ref !len in
      while !lo < !hi do
        let mid = (!lo + !hi) / 2 in
        if old_idx.(tails.(mid)) < old_idx.(i) then lo := mid + 1 else hi := mid
      done;
      let pos = !lo in
      if pos > 0 then prev.(i) <- tails.(pos - 1);
      tails.(pos) <- i;
      if pos = !len then incr len
    end
  done;
  (* walk back from the last tail of the longest chain *)
  if !len > 0 then begin
    let k = ref tails.(!len - 1) in
    while !k >= 0 do mask.(!k) <- true; k := prev.(!k) done
  end;
  mask

module Make (B : BACKEND) = struct
  type melem = { tag : string; key : string option; node : B.node;
                 mutable attrs : attr list; mutable children : mounted list;
                 handlers : (string, (unit -> unit) ref) Hashtbl.t }
  and mcomp = { mcid : string; mckey : string option; mutable msub : mounted;
                meff : reaction; cleanups : (unit -> unit) list ref;
                mfeed : (Obj.t -> unit) option   (* the props cell's setter, if [make] has props *) }
  and mounted = MText of B.node | MElem of melem | MComp of mcomp

  let rec mnode = function MText n -> n | MElem e -> e.node | MComp mc -> mnode mc.msub
  let ensure_handler handlers node ev f =
    match Hashtbl.find_opt handlers ev with
    | Some r -> r := f
    | None -> let r = ref f in Hashtbl.replace handlers ev r; B.listen node ev r
  let put_attr node handlers = function
    | Attr ("value", v) -> B.set_prop node "value" v
    | Attr ("checked", v) -> B.set_prop node "checked" v
    | Attr (k, v) -> B.set_attr node k v
    | Handler (ev, f) -> ensure_handler handlers node ev f
  let key_of_m = function MElem e -> e.key | MComp mc -> mc.mckey | _ -> None
  let key_of_v = function Elem { key; _ } -> key | Comp (_, { ckey; _ }) -> ckey | _ -> None
  let has_key v = key_of_v v <> None

  (* the namespace new elements are created in: inside an [<svg>] everything is SVG until a
     [<foreignObject>]. Creation is synchronous and depth-first (a component's first render included),
     so a dynamic flag carries it down; wherever creation starts from an EXISTING node — a component
     re-rendering, a replaced child, hydration recovery — the flag is re-read from that DOM parent. *)
  let in_svg = ref false
  let under parent f =
    let saved = !in_svg in
    in_svg := B.svg_parent parent;
    Fun.protect ~finally:(fun () -> in_svg := saved) f

  let rec create = function
    | Text s -> MText (B.create_text s)
    | Comp (_, c) -> mount_comp c
    | Fragment _ -> MText (B.create_text "")
    (* [Raw] is the SERVER-only escape hatch (to_html emits it verbatim). The client backend has no
       markup-injection op by design (XSS posture), so a Raw created client-side degrades to an INERT
       text node showing the markup source — visible and debuggable, never executed. *)
    | Raw (_, s) -> MText (B.create_text s)
    | Elem { tag; key; attrs; children; _ } ->
      let svg = !in_svg || tag = "svg" in
      let node = if svg then B.create_svg_element tag else B.create_element tag in
      let handlers = Hashtbl.create 4 in
      List.iter (put_attr node handlers) attrs;
      let saved = !in_svg in
      in_svg := svg && tag <> "foreignObject";
      let children =
        Fun.protect ~finally:(fun () -> in_svg := saved) (fun () ->
            List.map (fun ch -> let m = create ch in B.append node (mnode m); m) (flatten children))
      in
      MElem { tag; key; node; attrs; children; handlers }

  and instantiate ~first (c : comp) =
    let cleanups = ref [] in
    let current_cleanups = (rt ()).current_cleanups in
    let saved = !current_cleanups in
    current_cleanups := cleanups;
    (* the slot {!props} fills with this instance's props-cell setter (a [make] without props leaves
       it empty); same cid ⇒ same [make] ⇒ same props type, which is what makes the setter sound *)
    let slot = ref None in
    let saved_slot = !feed_slot in
    feed_slot := Some slot;
    let render = Fun.protect ~finally:(fun () -> feed_slot := saved_slot) c.setup in
    let sub = ref (`R (render, None)) in
    (* the enclosing mcomp, once built — the re-render effect must write the fresh mounted BACK into
       it (not only into [sub]): [mnode]/[unmount]/keyed moves all read [mcomp.msub], and a re-render
       whose root changes shape REPLACES the node, so a stale [msub] would point at detached DOM *)
    let mc_ref = ref None in
    let eff =
      mk_reaction (fun () -> match !sub with `R (render, m) ->
          let v = render () in
          let update nm =
            sub := `R (render, Some nm);
            match !mc_ref with Some mc -> mc.msub <- nm | None -> ()
          in
          (match m with
           | None -> update (first v)
           | Some old -> (match B.parent (mnode old) with
               | Some p -> update (under p (fun () -> reconcile ~parent:p old v))
               | None -> ())))
    in
    run_effect eff;
    current_cleanups := saved;
    let m = (match !sub with `R (_, Some m) -> m | _ -> failwith "comp produced nothing") in
    let mc = { mcid = c.cid; mckey = c.ckey; msub = m; meff = eff; cleanups; mfeed = !slot } in
    mc_ref := Some mc;
    MComp mc
  and mount_comp c = instantiate ~first:create c

  (* the adopted SSR node [dom] doesn't match what this vnode expects (SSR/CSR drift): build the
     node fresh and swap it in over the wrong one, so a [<div>] vnode never silently adopts a
     [<span>] and patches the wrong node. *)
  and hydrate_recover dom vnode =
    let m = match B.parent dom with Some p -> under p (fun () -> create vnode) | None -> create vnode in
    (match B.parent dom with Some p -> B.replace p (mnode m) dom | None -> ());
    m

  and hydrate dom = function
    | Text _ as v ->
      (* the adoptee must be a text node; a drifted element here would be patched as text *)
      if B.is_text dom then MText dom else hydrate_recover dom v
    | Comp (_, c) -> instantiate ~first:(fun v -> hydrate dom v) c
    | Fragment _ -> MText dom
    (* Raw was SSR-emitted verbatim — adopt whatever node it produced as-is (opaque, never patched) *)
    | Raw _ -> MText dom
    | (Elem { tag; key; attrs; children; _ }) as v ->
      (* tag must match; otherwise adopt-in-place would corrupt the tree on the first patch *)
      if B.node_tag dom <> Some (String.lowercase_ascii tag) then hydrate_recover dom v
      else begin
        let handlers = Hashtbl.create 4 in
        List.iter (function Handler (ev, f) -> ensure_handler handlers dom ev f | Attr _ -> ()) attrs;
        let children = List.mapi (fun i ch ->
          match B.child dom i with
          | Some d -> hydrate d ch
          | None -> let m = under dom (fun () -> create ch) in B.append dom (mnode m); m) (flatten children) in
        MElem { tag; key; node = dom; attrs; children; handlers }
      end

  and unmount = function
    | MComp mc -> List.iter (fun f -> f ()) !(mc.cleanups); dispose mc.meff; unmount mc.msub
    | MElem e -> List.iter unmount e.children
    | MText _ -> ()

  and patch_attrs e new_attrs =
    List.iter (function
      | Attr ("value", v) -> if B.get_prop e.node "value" <> v then B.set_prop e.node "value" v
      | Attr ("checked", v) -> B.set_prop e.node "checked" v
      | Attr (k, v) -> if B.get_attr e.node k <> Some v then B.set_attr e.node k v
      | Handler (ev, f) -> ensure_handler e.handlers e.node ev f) new_attrs;
    List.iter (function
      | Attr (k, _) when not (List.exists (function Attr (k2, _) -> k2 = k | _ -> false) new_attrs) ->
        (* [checked]/[value] are live DOM PROPERTIES, not plain attributes: removeAttribute never clears
           them, so a controlled checkbox toggled off (or an input cleared) via re-render would keep its old
           state. Set the property empty instead — [x.checked = ("" <> "")] = false, [x.value = ""]. *)
        if k = "checked" || k = "value" then B.set_prop e.node k "" else B.remove_attr e.node k
      | _ -> ()) e.attrs

  and reconcile ~parent m vnode : mounted =
    match m, vnode with
    | MText t, Text s -> (if B.get_text t <> s then B.set_text t s); m
    | MElem e, Elem { tag; attrs; children; _ } when e.tag = tag ->
      patch_attrs e attrs; e.attrs <- attrs;
      e.children <- reconcile_children ~parent:e.node e.children (flatten children); m
    | MComp mc, Comp (_, c) when mc.mcid = c.cid && mc.mckey = c.ckey ->
      (* kept: no second setup — but the parent re-described it, so feed it the new props *)
      (match mc.mfeed with
       | Some deliver ->
         let saved = !feeding in
         feeding := Some deliver;
         Fun.protect ~finally:(fun () -> feeding := saved) (fun () -> let (_ : unit -> vnode) = c.setup () in ())
       | None -> ());
      m
    | _ -> unmount m; let m' = under parent (fun () -> create vnode) in B.replace parent (mnode m') (mnode m); m'

  and reconcile_children ~parent olds news =
    under parent (fun () -> if List.exists has_key news then keyed ~parent olds news else positional ~parent olds news)
  and positional ~parent olds news = match olds, news with
    | o :: os, n :: ns -> let m = reconcile ~parent o n in m :: positional ~parent os ns
    | [], n :: ns -> let m = create n in B.append parent (mnode m); m :: positional ~parent [] ns
    | o :: os, [] -> unmount o; B.remove parent (mnode o); positional ~parent os []
    | [], [] -> []
  and keyed ~parent olds news =
    (* every child gets an identity: its own key, or — for an unkeyed sibling of keyed ones (a static
       sidebar beside a keyed panel) — its ordinal among the UNKEYED children, so it matches its old self
       positionally (React's implicit index key). A user key can't collide: the implicit one starts with
       a NUL. Without this an unkeyed child was re-created on every parent render and its old copy never
       removed — the DOM grew a duplicate per render. *)
    let identities key_of l =
      let u = ref 0 in
      List.map (fun x -> match key_of x with Some k -> k | None -> let i = !u in incr u; "\000" ^ string_of_int i) l
    in
    (* index olds by identity -> (mounted, old position) *)
    let map = Hashtbl.create 16 in
    List.iteri (fun i (k, m) -> Hashtbl.replace map k (m, i)) (List.combine (identities key_of_m olds) olds);
    let used = Hashtbl.create 16 in
    let ids = Array.of_list (identities key_of_v news) in
    let news = Array.of_list news in
    let n = Array.length news in
    let result = Array.make n (MText (B.create_text "")) in
    let old_idx = Array.make n (-1) in     (* previous position of each new child, -1 if fresh *)
    Array.iteri (fun i vn ->
        let k = ids.(i) in
        match Hashtbl.find_opt map k with
        | Some (m, oi) when not (Hashtbl.mem used k) ->
          Hashtbl.replace used k ();
          result.(i) <- reconcile ~parent m vn;
          old_idx.(i) <- oi
        | _ -> result.(i) <- create vn (* fresh: old_idx stays -1 *)) news;
    (* remove the olds that no longer appear *)
    List.iter2 (fun k m -> if not (Hashtbl.mem used k) then begin unmount m; B.remove parent (mnode m) end)
      (identities key_of_m olds) olds;
    (* place into final order with MINIMAL moves: nodes whose old positions already form an
       increasing run (the LIS) are in correct relative order and stay put; everything else —
       fresh nodes and out-of-order kept nodes — is inserted before its right neighbour. Right to
       left so the reference node [result.(i+1)] is already in its final position. *)
    let stay = lis_mask old_idx in
    for i = n - 1 downto 0 do
      if not (i >= 0 && old_idx.(i) >= 0 && stay.(i)) then begin
        let ref_node = if i + 1 < n then Some (mnode result.(i + 1)) else None in
        B.insert_before parent (mnode result.(i)) ref_node
      end
    done;
    Array.to_list result

  (* hydrate or render under [container]: first run adopts the SSR root, later runs diff.
     Returns a disposer that stops the root render effect (so it never re-runs on a later
     signal write) AND unmounts the whole tree — running every component's cleanups + the
     nested effect disposals. Idempotent. [mount_root] is this with the handle dropped, so
     its public type is unchanged; an embedder that owns a sub-tree's lifetime calls
     [mount_root_disposable] and disposes on teardown. *)
  let mount_root_disposable container (render : unit -> vnode) =
    let mounted = ref None in
    let eff = mk_reaction (fun () ->
        let vnode = render () in
        match !mounted with
        | None -> (match B.first_child container with
            | Some first -> mounted := Some (hydrate first vnode)
            | None -> let m = create vnode in B.append container (mnode m); mounted := Some m)
        | Some m -> mounted := Some (reconcile ~parent:container m vnode)) in
    run_effect eff;
    fun () ->
      dispose eff;
      (match !mounted with Some m -> unmount m | None -> ());
      mounted := None
  let mount_root container render = ignore (mount_root_disposable container render : unit -> unit)
end
