(* The js_of_ocaml BACKEND for the core reconciler, plus the hydrate/render entry. The
   diff algorithm itself lives in Fur.Reconcile (core, platform-agnostic + unit-tested
   with a fake backend); here we only map its operations onto the real DOM. *)
open Js_of_ocaml

module Jsoo : Fur.BACKEND with type node = Dom.node Js.t = struct
  type node = Dom.node Js.t
  let u = Js.Unsafe.inject
  let doc = Dom_html.document
  let create_text s = (doc##createTextNode (Js.string s) :> Dom.node Js.t)
  let create_element tag = (doc##createElement (Js.string tag) :> Dom.node Js.t)
  let svg_ns = "http://www.w3.org/2000/svg"
  let create_svg_element tag =
    (Js.Unsafe.meth_call doc "createElementNS" [| u (Js.string svg_ns); u (Js.string tag) |] : Dom.node Js.t)
  let svg_parent n =
    (try Js.to_string (Js.Unsafe.get n (Js.string "namespaceURI")) = svg_ns with _ -> false)
    && (try Js.to_string (Js.Unsafe.get n (Js.string "localName")) <> "foreignObject" with _ -> true)
  let get_text n = (try Js.to_string (Js.Unsafe.get n (Js.string "data")) with _ -> "")
  let set_text n s = Js.Unsafe.set n (Js.string "data") (Js.string s)
  let get_attr n k =
    let o = Js.Unsafe.meth_call n "getAttribute" [| u (Js.string k) |] in
    Js.Opt.case o (fun () -> None) (fun v -> Some (Js.to_string v))
  let set_attr n k v = ignore (Js.Unsafe.meth_call n "setAttribute" [| u (Js.string k); u (Js.string v) |])
  let remove_attr n k = ignore (Js.Unsafe.meth_call n "removeAttribute" [| u (Js.string k) |])
  let set_prop n k v =
    if k = "checked" then Js.Unsafe.set n (Js.string "checked") (Js.bool (v <> ""))
    else Js.Unsafe.set n (Js.string k) (Js.string v)
  let get_prop n k = (try Js.to_string (Js.Unsafe.get n (Js.string k)) with _ -> "")
  let append p c = Dom.appendChild p c
  let insert_before p c r = match r with
    | Some r -> Dom.insertBefore p c (Js.some r)
    | None -> Dom.appendChild p c
  let remove p c = Dom.removeChild p c
  let node_tag_of n =
    Js.Opt.case (Dom.CoerceTo.element n) (fun () -> None) (fun el -> Some (String.lowercase_ascii (Js.to_string el##.tagName)))
  let replace p nw od = Dom.replaceChild p nw od
  let parent n = Js.Opt.to_option n##.parentNode
  (* an <img> already in the document when its onLoad/onError attaches — a server-rendered image
     hydrating — may have settled long before: its event fired with nobody listening, and would never
     come again. So an already-settled image runs the matching handler once, on the next tick, unless
     the real event got there first. A freshly created element attaches before it is inserted
     (never connected here), so it only ever sees the real event. *)
  let settled_image n ev =
    (ev = "load" || ev = "error")
    && (try Js.to_bool (Js.Unsafe.get n (Js.string "isConnected")) with _ -> false)
    && node_tag_of n = Some "img"
    && (try Js.to_bool (Js.Unsafe.get n (Js.string "complete")) with _ -> false)
    && get_attr n "src" <> None
    &&
    let loaded = (try Js.float_of_number (Js.Unsafe.get n (Js.string "naturalWidth")) with _ -> 0.) > 0. in
    if ev = "load" then loaded else not loaded
  let listen n ev r =
    let seen = ref false in
    ignore (Dom.addEventListener n (Dom.Event.make ev)
      (Dom.handler (fun e -> seen := true; Fur_dispatch.set (Js.Unsafe.inject e);
        Fun.protect ~finally:Fur_dispatch.clear (fun () -> !r ()); Js._true)) Js._false);
    if settled_image n ev then
      ignore (Dom_html.window##setTimeout (Js.wrap_callback (fun () -> if not !seen then (seen := true; !r ()))) (Js.number_of_float 0.))
  let child n i = Js.Opt.to_option (n##.childNodes##item i)
  let first_child n = Js.Opt.to_option n##.firstChild
  (* hydration validation: use the typed nodeType coercions. An element exposes tagName (lowered);
     a text node coerces via CoerceTo.text. Drift (e.g. a <div> vnode over an SSR <span>) is then
     detected by the reconciler and recovered instead of corrupting the tree. *)
  let node_tag n =
    Js.Opt.case (Dom.CoerceTo.element n)
      (fun () -> None)
      (fun el -> Some (String.lowercase_ascii (Js.to_string el##.tagName)))
  let is_text n = Js.Opt.test (Dom.CoerceTo.text n)
end

module D = Fur.Reconcile (Jsoo)

let hydrate_root (container : Dom_html.element Js.t) (render : unit -> Fur.vnode) =
  ignore (D.mount_root (container :> Dom.node Js.t) render)
