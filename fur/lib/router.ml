(* An app is mounted at a BASE prefix (""/"/admin"/"/shop"). It declares routes
   RELATIVE to that base ("/products/:id"), so it's location-transparent: the same
   app works at any base. The base is injected once, never baked into patterns.

   - Server: the dispatcher strips the base, sets [current] to the relative path,
     renders the outlet. (One mount table; longest base prefix wins.)
   - Client: [set_path] relativizes window.location; the outlet re-renders on the
     [current] signal; [navigate]/click-interception pushState within scope.
   - [href]/[build] do REVERSE routing (named route + params -> URL), so links are
     derived from the route table, not fragile hardcoded strings. *)

open Reactive
open Markup
module Platform = Fur_platform

(* a page is just a component (unit -> render). Its route params come from the
   ambient `param` accessor, so pages and components have the SAME shape. *)
type page = unit -> (unit -> vnode)
type route = { pattern : Paw_pattern.t; name : string; page : page }
type t = { base : string; mutable routes : route list; not_found : page option;
           current : string signal; mutable cur_params : Matcher.params;
           search : (string * string) list signal;  (* the current URL's query, decoded *)
           (* set by [outlet] on every render: true when the current path matched no route (so the
              not_found fallback — or an empty outlet — rendered). The SSR driver reads it after
              rendering to return a 404 status for an unmatched page. *)
           mutable last_not_found : bool }

let make ?(base = "") ?not_found () =
  { base; routes = []; not_found; current = signal "/"; cur_params = []; search = signal [];
    last_not_found = false }

(* the ACTIVE app for THIS render — lets pages/components reach the router (for p, param, href) without
   importing it, so there's no instance/registration cycle. PER-REQUEST: stored in the fiber-local
   render context (the browser keeps the single global, one document), so concurrent server renders
   never fight over it. The server activates a per-request CLONE (see [clone_for_render]) so the path
   signal is per-request too. The Obj cast is sound + contained here (only Router stores/reads "router"). *)
let activate (t : t) = Platform.slot_set "router" (Obj.repr t)

let current () : t =
  match Platform.slot_get "router" with
  | Some o -> (Obj.obj o : t)
  | None -> failwith "Router: no active app (call activate)"

(* a per-request copy of the app router for a SERVER render: same routes, but its OWN path signal +
   params, so two concurrent requests to the same app never share (and corrupt) the current path. *)
let clone_for_render (t : t) : t =
  { t with current = signal "/"; cur_params = []; search = signal []; last_not_found = false }

(* did the LAST outlet render fall through to the not_found route (no pattern matched the current
   path)? The SSR driver reads this after rendering to choose the HTTP status (404 vs 200). Per-request
   on the server (each render uses a [clone_for_render] with its own flag), so concurrent requests
   never share it; the browser keeps the single global, one document. *)
let rendered_not_found (t : t) : bool = t.last_not_found

(* the path whose page raised {!Missing} rides in the render's seed: the SSR retry renders the
   not_found page in its place, and so does the browser's first render of the SAME path (the SSR 404
   and the hydrated page agree); navigating anywhere else renders as usual *)
let missing_key = "__fur_missing"
let render_missing (t : t) = Data.put_seed missing_key (peek t.current)
let is_missing rel = Hashtbl.find_opt (Data.seed_table ()) missing_key = Some rel
(* let a MATCHED page declare itself a miss (e.g. /post/:slug where the slug has no article), so the SSR
   driver returns a real 404 instead of a soft-200. Sets the active router's flag; the outlet re-sets it
   false on each render pass when the route matches, so a page must call this on every render where the
   record is absent (the natural shape: it renders its not-found view AND calls this in the same branch). *)
let mark_not_found () = (current ()).last_not_found <- true

let page ?name pattern p t =
  t.routes <- t.routes @ [ { pattern = Paw_pattern.of_string pattern; name = Option.value name ~default:pattern; page = p } ];
  t

(* the first route that takes a relative path, and what stands in its holes *)
let route t rel =
  let names = Paw_path.split rel in
  List.find_map (fun r -> Option.map (fun params -> (r, params)) (Paw_pattern.read r.pattern names)) t.routes

let relativize base abs =
  if base = "" || base = "/" || not (Paw_path.covers base abs) then abs
  else match String.sub abs (String.length base) (String.length abs - String.length base) with "" -> "/" | rel -> rel
let absolutize base rel =
  if base = "" || base = "/" then rel else if rel = "/" then base else base ^ rel

(* does one of this app's routes match [href] (an absolute path, query/hash ignored)? A miss is not
   this app's page — a server form, a handler, another app on the host, a real 404 — so the client
   router leaves it to a full page load instead of rendering its own not-found for it *)
let handles (t : t) (href : string) : bool =
  let cut = match String.index_opt href '?', String.index_opt href '#' with
    | Some i, Some j -> String.sub href 0 (min i j)
    | Some i, None | None, Some i -> String.sub href 0 i
    | None, None -> href
  in
  (* with two slashes at its beginning it names another host *)
  let of_this_host = String.starts_with ~prefix:"/" cut && not (String.starts_with ~prefix:"//" cut) in
  let path = Paw_path.plain cut in
  of_this_host && Paw_path.covers t.base path && Option.is_some (route t (relativize t.base path))

(* a query string → decoded pairs, like a form (see Url.parse) *)
let parse_query = Url.parse

let base t = t.base                          (* the app's mount prefix *)
let current_path t = get t.current          (* reactive: relative path *)
(* [abs] is a request TARGET: the path, maybe with [?query] (and a [#fragment], which never reaches a
   server and is ignored). Routes match the path alone; the query feeds [query]/[query_params]. The path of
   a request is plain, and here that of the browser becomes it: both sides render the same page of it. *)
let set_path t abs =
  let abs = match String.index_opt abs '#' with Some i -> String.sub abs 0 i | None -> abs in
  let path, q =
    match String.index_opt abs '?' with
    | None -> (abs, "")
    | Some i -> (String.sub abs 0 i, String.sub abs (i + 1) (String.length abs - i - 1))
  in
  set t.current (relativize t.base (Paw_path.plain path));
  set t.search (parse_query q)
let query_params t = get t.search           (* reactive: the current query, decoded *)
let set_params t params = t.cur_params <- params

(* reverse routing: build the RELATIVE path for a named route + params *)
let build t name args =
  match List.find_opt (fun r -> r.name = name) t.routes with
  | None -> failwith ("router: unknown route " ^ name)
  | Some r -> Paw_pattern.fill r.pattern args
(* absolute (base-prefixed) href for a named route *)
let href t name args = absolutize t.base (build t name args)
let at base pattern args = absolutize base Paw_pattern.(fill (of_string pattern) args)

(* What Printf makes of a format, with each hole through [hole]: of its result nobody can tell any more whether a slash is
   one of the format or belongs to a name that was put in. *)
let rec print ~hole b (made : (unit, string) CamlinternalFormat.acc) =
  let add before s = print ~hole b before; Buffer.add_string b s in
  match made with
  | End_of_acc -> ()
  | Acc_string_literal (before, s) -> add before s
  | Acc_char_literal (before, c) -> add before (String.make 1 c)
  | Acc_data_string (before, s) -> add before (hole s)
  | Acc_data_char (before, c) -> add before (hole (String.make 1 c))
  | Acc_delay (before, f) -> add before (hole (f ()))
  | Acc_formatting_lit (before, lit) -> add before (CamlinternalFormat.string_of_formatting_lit lit)
  | Acc_formatting_gen (before, _) | Acc_flush before -> add before ""
  | Acc_invalid_arg (_, why) -> invalid_arg why

(* Typed, base-aware path building — the Phoenix [~p"/users/#{id}"] flavour, but
   leaning on OCaml's already-typed format strings (the %d/%s IS the type).
   [path] is for IN-APP links: typesafe holes, the base is auto-prefixed, and the
   built path is dev-checked against the route table (a typo fails fast — "knows
   its allowed paths"). [ext] is the OUTER-REACH escape hatch: a raw url with no
   base and no check, for linking to other apps / external sites. *)
let path t (CamlinternalFormatBasics.Format (fmt, _) : ('a, unit, string) format) : 'a =
  let link made =
    let written hole =
      let b = Buffer.create 64 in
      print ~hole b made;
      let s = Buffer.contents b in
      let path = match Seq.find (fun (_, c) -> c = '?' || c = '#') (String.to_seqi s) with Some (i, _) -> i | None -> String.length s in
      (Paw_path.plain (String.sub s 0 path), String.sub s path (String.length s - path))
    in
    let path, query = written Paw_path.encode in
    let spread path = List.find_map (fun r -> Paw_pattern.spread r.pattern path) t.routes in
    let path =
      match spread path with
      | Some path -> path
      (* the value is one that no path can have, as ""; that is no mistake of the link, and no reason for the page to fail *)
      | None when Option.is_some (spread (fst (written (fun v -> if Paw_path.is_name v then Paw_path.encode v else "_")))) -> path
      | None -> failwith (Printf.sprintf "router: path %S matches no route (use Router.ext for outer reach)" path)
    in
    absolutize t.base path ^ query
  in
  CamlinternalFormat.make_printf link End_of_acc fmt
let ext fmt = Printf.sprintf fmt

(* navigation: push history via the linked platform, sync the path, run mounts.
   [sync_path] is the popstate path (already navigated; no push). No runtime hook.
   The path-set is wrapped in [flush_sync] so the outlet re-renders SYNCHRONOUSLY and the new
   page's components mount (queuing their [on_mount]s) BEFORE [flush_mounts] runs them — under
   the batched scheduler a bare [set] would defer the re-render to a microtask, leaving the new
   mounts unflushed. *)
let sync_path abs = flush_sync (fun () -> set_path (current ()) abs); flush_mounts ()
(* in the browser, a path this app has no page for (a server form, another app, a real 404) is a full
   page load — the same rule a clicked link follows *)
let navigate abs =
  if !is_browser && not (handles (current ()) abs) then Platform.location_assign abs
  else (Platform.push_state abs; sync_path abs)

(* the routed outlet: a component that reactively renders the matched page,
   keyed by the relative path so a path change swaps the page instance *)
let outlet t : vnode =
  comp ~cid:"__router_outlet" (fun () -> fun () ->
    let rel = get t.current in
    match (if is_missing rel then None else route t rel) with
    | Some (r, params) -> t.last_not_found <- false; t.cur_params <- params; comp ~cid:rel r.page
    (* the unmatched path binds as the tail, like a matched catch-all's: no leading slash *)
    | None -> t.last_not_found <- true; t.cur_params <- Option.get (Matcher.match_one ~pattern:"/*" rel);
      (match t.not_found with
       | Some pg -> comp ~cid:("__nf:" ^ rel) pg
       | None -> text ""))

(* ambient param access for the active app's current route (page reads `param "id"`
   instead of receiving + destructuring a params assoc) *)
let param name = Matcher.param (current ()).cur_params name
let param_or name d = match param name with Some v -> v | None -> d
