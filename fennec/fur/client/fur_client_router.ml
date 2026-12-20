(* Client navigation for Fur.Router: sets the initial relative path from the URL,
   wires pushState + popstate, and intercepts in-scope same-origin anchor clicks so
   navigation within the mount never does a full reload. The only browser half of
   the router — the matching/reverse-routing is shared, isomorphic code. *)
open Js_of_ocaml

let u = Js.Unsafe.inject
let pathname () = Js.to_string Dom_html.window##.location##.pathname
(* what the router syncs to: the path plus the query, so [Fur.query] reads [location.search] *)
let target () = pathname () ^ Js.to_string Dom_html.window##.location##.search
let starts_with ~prefix s =
  String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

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
                       let base = Fur.Router.base t in
                       (* scope by the href's PATH: "/app?page=2" is as in-scope as "/app" *)
                       let path =
                         match String.index_from_opt href 0 '?', String.index_from_opt href 0 '#' with
                         | Some i, Some j -> String.sub href 0 (min i j)
                         | Some i, None | None, Some i -> String.sub href 0 i
                         | None, None -> href
                       in
                       (* in scope = under the mount AND one of its routes: a link to a server page on the
                          same host (a form, a handler, another app) is left to a full page load *)
                       let in_scope =
                         starts_with ~prefix:"/" href && not (starts_with ~prefix:"//" href)
                         && (base = "" || path = base || starts_with ~prefix:(base ^ "/") path)
                         && Fur.Router.handles t path
                       in
                       if in_scope then begin
                         ignore (Js.Unsafe.meth_call ev "preventDefault" [||]);
                         Fur.Router.navigate href;
                         Js._false
                       end else Js._true))))
            Js._false)
