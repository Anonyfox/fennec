(* Server render driver. Dispatches a request to a mounted app (longest base wins,
   strips the base), runs its data fetches between render passes, then assembles the
   app's chosen document. Generic over the generated [mount list].

   Per-request isolation: the Data context (seed + source), the Head tag registry, AND the active Router
   are ALL per-request — [handler] wraps each render in [Fur.Data.with_context] and
   activate a per-request CLONE of the app router (its own path signal), so concurrent renders across
   fibers AND domains never share or leak title/meta, data seeds, or the active route. *)

(* [target] is the request path, maybe with [?query] (Paw.app hands the renderer both): mounts match the
   path alone; the router gets the whole target, so [Fur.query] works during SSR *)
let dispatch mounts target = Fur.mount_of mounts (match String.index_opt target '?' with Some i -> String.sub target 0 i | None -> target)

(* The render — no Eio I/O (the [?source] fetcher is in-process). This is the shape
   [Endpoint.app] consumes directly (path -> page option): [None] when no mount claims the path (fall
   through to the endpoint's own 404), else the page, which is rendered when it is asked for: 200 for a
   matched one, 404 when the path fell to the app's not_found page (rest__.mlx). It STILL wraps in [Fur.Data.with_context]:
   a pure render does not yield, but it DOES run in parallel across domains on the real server, so the
   per-request globals it touches (Data seed + Head registry) must be fiber-local or two concurrent
   renders would race on — and leak — them. (Router active/current is set fresh below each call.)

   [?source] turns on server-side data: an in-process (path -> string option) fetcher
   run between render passes (synchronously — the source is in-process). Each pass renders,
   collects the data keys the tree asked for, fetches + seeds them, and re-renders until the
   tree stops asking (or 16 passes): the pass that asks for nothing new IS the page, so a page
   with no data renders exactly once. The seed is embedded for fast-render on the client.

   A request may want one value of the page and not the page ({!Fur.Data.asked}): the browser asks so for the data
   of a component again. The page is rendered all the same, for it may say no: that value is all that is answered.

   [?styles] is inlined into the document <style> (the extracted, scoped [%%style] of the
   app's components). Asset URLs (js/css <link>/<script>) stay the document template's
   concern; ctx.client_js is left empty (external bundle, served by the framework). *)
let handler ?(styles = "") ?(head_extra = "") ?source ~(mounts : Fur.mount list) (request : string) =
  let address, wanted = Fur.Data.asked request in
  (* [instead_of]: a page that raises [Missing] (its record isn't there, or isn't there for this caller) is answered by
     the app's own not-found page, rendered in its place — a real 404, never a 500. It is a render of its own: what the
     first one had fetched is not for whoever gets this one. Only what Fur itself had put into the seeds comes along, as
     the message that a session gives out once. *)
  let rec page ?instead_of (m : Fur.mount) =
    (* per-request isolation: each render gets its own fiber-local seed table + Head registry + a clone
       of the app router (its own path signal), so parallel renders across domains never share or leak
       any of them — title/meta, data seeds, OR the active route *)
    Fur.Data.with_context @@ fun () ->
    let router = Fur.Router.clone_for_render m.router in
    Fur.Router.activate router;
    Fur.Router.set_path router address;
    Option.iter
      (fun seeds ->
        Hashtbl.iter (fun key text -> if String.starts_with ~prefix:"__fur_" key then Fur.Data.put_seed key text) seeds;
        Fur.Router.render_missing router)
      instead_of;
    let render_root = m.root () in
    let pending : (string, unit) Hashtbl.t = Hashtbl.create 8 in
    let attempted : (string, unit) Hashtbl.t = Hashtbl.create 8 in
    Fur.Data.set_source (fun key _ ->
        if (not (Hashtbl.mem pending key)) && (not (Hashtbl.mem attempted key))
           && not (Hashtbl.mem (Fur.Data.seed_table ()) key)
        then Hashtbl.replace pending key ());
    let rec passes n =
      let html = Fur.to_html (render_root ()) in
      if Hashtbl.length pending = 0 || n > 16 then html
      else begin
        let batch = Hashtbl.fold (fun k () acc -> k :: acc) pending [] in
        Hashtbl.clear pending;
        List.iter
          (fun key ->
            Hashtbl.replace attempted key ();
            if Fur.Data.fetch key = None then Option.iter (Fur.Data.put_seed key) (Option.bind source (fun source -> source key)))
          batch;
        passes (n + 1)
      end
    in
    match (passes 0, wanted) with
    | exception Fur.Missing when instead_of = None -> page ~instead_of:(Fur.Data.seed_table ()) m
    | _, Some key -> Fur.Data.answer key
    | body, None ->
      let ctx =
        { Fur.Doc.head = Fur.Head.to_ssr () ^ head_extra; lang = Option.value (Fur.Head.resolved_lang ()) ~default:""; data = Fur.Data.to_script ();
          body; styles; client_js = ""; bundle = Fur.mount_bundle m; islands = Fur.Island.used () }
      in
      (* an unmatched path renders the app's not_found page (rest__.mlx) — return it with a 404 status so
         crawlers and clients see a real not-found, not a soft-404 (200). A matched page is 200. *)
      let status = if Fur.Router.rendered_not_found router then 404 else 200 in
      let size = 4096 + String.length body + String.length ctx.data + String.length styles in
      `Html (status, Fur.document ~size (m.document ctx))
  in
  dispatch mounts address |> Option.map (fun m () -> page m)
