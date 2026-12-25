(* Client runtime boot. Picks the app whose base matches the URL, activates it,
   hydrates the SSR'd #app, then consumes the seed + runs head/mounts. Generic over
   the generated [mount list] — no per-app code. *)
open Js_of_ocaml

let install_data = Fur_client_data.install

let start (mounts : Fur.Mount.t list) =
  Fur_client_data.install ();
  match Fur.Mount.of_path mounts (Fur_client_router.pathname ()) with
  | None -> ()
  | Some m ->
    Fur.Router.activate m.router;
    Fur_client_router.install m.router;
    let app = Js.Opt.get (Dom_html.document##getElementById (Js.string "app")) (fun () -> failwith "no #app") in
    Fur_dom.hydrate_root app (m.root ());
    Fur.Data.clear_seed ();
    Fur_head.start ();
    Fur.flush_mounts ();
    (* a stable, app-agnostic "client booted + hydrated" signal, so e2e drivers can await
       hydration deterministically instead of guessing at app-specific DOM. *)
    Js.Unsafe.set Dom_html.window (Js.string "__fur_hydrated") Js._true

(* Boot a page that stands by itself: its router has no routes and tells components the address — load the SSR seed,
   hydrate the single [view] (it reads its payload from the seed → byte-identical to the
   server render), then signal hydration. All in-page interactivity + live data work; navigation is
   real links (full loads), so there is nothing to route. *)
let start_page ~into (view : unit -> Fur.vnode) =
  Fur_client_data.install ();
  let root = Js.Opt.get (Dom_html.document##getElementById (Js.string into)) (fun () -> failwith ("no #" ^ into)) in
  let location = Dom_html.window##.location in
  let router = Fur.Router.make () in
  Fur.Router.activate router;
  Fur.Router.set_path router (Js.to_string location##.pathname ^ Js.to_string location##.search);
  Fur_dom.hydrate_root root view;
  Fur.Data.clear_seed ();
  Fur_head.start ();
  Fur.flush_mounts ();
  Js.Unsafe.set Dom_html.window (Js.string "__fur_hydrated") Js._true
