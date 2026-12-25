(* Client navigation for Fur.Router: sets the initial relative path from the URL,
   wires pushState + popstate, and intercepts in-scope same-origin anchor clicks so
   navigation within the mount never does a full reload. The only browser half of
   the router — the matching/reverse-routing is shared, isomorphic code. *)
open Js_of_ocaml

let u = Js.Unsafe.inject
(* in its one form, as the server has read it *)
let pathname () = Paw_path.plain (Js.to_string Dom_html.window##.location##.pathname)
(* what the router syncs to: the path plus the query, so [Fur.query] reads [location.search] *)
let target () = pathname () ^ Js.to_string Dom_html.window##.location##.search

let install (t : Fur.Router.t) =
  (* initial relative path BEFORE hydration, so the first client render == SSR *)
  Fur.Router.set_path t (target ());
  (* navigation now lives in core: Fur.navigate = Platform.push_state + sync_path +
     flush_mounts; Fur.sync_path = path + flush (for popstate, already navigated). *)
  ignore (Dom_html.addEventListener Dom_html.window Dom_html.Event.popstate
            (Dom_html.handler (fun _ -> Fur.sync_path (target ()); Js._true)) Js._false);
  (* hijack plain left-clicks on in-scope, same-origin anchors *)
  ignore (Dom_html.addEventListener Dom_html.document Dom_html.Event.click
            (Dom_html.handler (fun ev ->
               let m = Js.Unsafe.coerce ev in
               if Js.to_bool m##.metaKey || Js.to_bool m##.ctrlKey
                  || Js.to_bool m##.shiftKey || Js.to_bool m##.altKey then Js._true
               else
                 let target = (Js.Unsafe.coerce ev)##.target in
                 if not (Js.Optdef.test (Js.Unsafe.get target (Js.string "closest"))) then Js._true
                 else
                   let a : Dom_html.element Js.t Js.opt =
                     Js.Unsafe.meth_call target "closest" [| u (Js.string "a") |] in
                   Js.Opt.case a (fun () -> Js._true) (fun a ->
                     let hopt : Js.js_string Js.t Js.opt =
                       Js.Unsafe.meth_call a "getAttribute" [| u (Js.string "href") |] in
                     Js.Opt.case hopt (fun () -> Js._true) (fun h ->
                       let href = Js.to_string h in
                       (* a link to a server page on the same host (a form, a handler, another app) is left to
                          a full page load *)
                       if Fur.Router.handles t href then begin
                         ignore (Js.Unsafe.meth_call ev "preventDefault" [||]);
                         Fur.Router.navigate href;
                         Js._false
                       end else Js._true))))
            Js._false)
