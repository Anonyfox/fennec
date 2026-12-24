(* Client SOURCE + seed loader — the only browser-specific half of the data layer. It
   loads window.__FUR_DATA__ (the SSR fast-render seed) into the seed table so seeded
   resources resolve synchronously on hydration (no loading flash), and installs a REAL
   network fetch (XHR GET key) as Fur.Data.source for client-only data and explicit
   refetches. The server impl lives in the SSR driver; both satisfy the same hook
   signature (the SOURCE functor, as a ref). *)
open Js_of_ocaml

let install () =
  Fur.is_browser := true;
  (* localStorage lives in the browser Platform impl — nothing to install here. *)
  let d : 'a Js.Optdef.t = Js.Unsafe.get Dom_html.window (Js.string "__FUR_DATA__") in
  Js.Optdef.iter d (fun obj ->
      let keys = Js.to_array (Js.object_keys obj) in
      Array.iter
        (fun k ->
          let v = Js.to_string (Js.Unsafe.get obj k) in
          Fur.Data.put_seed (Js.to_string k) v)
        keys);
  (* a real async GET: the key IS the URL. Resolves on a later tick (the response),
     exercising the loading -> ready transition; same-origin, so it reaches the app's
     own /api/* routes.

     The key of a component's own data is a query alone ("?fennec-data=…"): the page that is open has it, so it is asked
     by its own address, with this behind its own query. What comes back as a page is no value: somebody was sent to the
     login, say. *)
  Fur.Data.set_source
    (fun key k ->
      let of_this_page = String.starts_with ~prefix:"?" key in
      let address =
        if not of_this_page then key
        else
          let here = Dom_html.window##.location in
          let query = Js.to_string here##.search in
          Js.to_string here##.pathname
          ^ if String.length query < 2 then key else query ^ "&" ^ String.sub key 1 (String.length key - 1)
      in
      let xhr = XmlHttpRequest.create () in
      xhr##_open (Js.string "GET") (Js.string address) Js._true;
      let is_page () =
        String.starts_with ~prefix:"text/html" (Js.Opt.case (xhr##getResponseHeader (Js.string "content-type")) (fun () -> "") Js.to_string)
      in
      xhr##.onreadystatechange :=
        Js.wrap_callback (fun () ->
            if xhr##.readyState = XmlHttpRequest.DONE && xhr##.status = 200 && not (of_this_page && is_page ()) then
              k (Js.to_string (Js.Opt.get xhr##.responseText (fun () -> Js.string ""))));
      xhr##send Js.null)
