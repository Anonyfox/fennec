(* The handler RESPONSE side: render a Fur component tree to an HTML response through the SAME SSR
   engine that the SPA apps use (Head metadata + scoped [%%style] + a document template) but STATIC —
   no fast-render seed, no client bundle, no hydration. Plus the response niceties (redirect + flash,
   fragment, status) and the hidden-field helpers (CSRF, method override) a hand-authored .mlx form
   needs. A handler is a [Conn.t -> Conn.t] that reads typed inputs ({!Form}/{!Action}), runs its
   Pulse/Accounts logic, and answers with one of these. *)

module Conn = Paw.Conn
module Drawing = Fennec_fur_handler.Drawing
module Session = Paw.Session
module Csrf = Paw.Csrf

(* a minimal STATIC document shell — head (charset + responsive viewport + resolved metadata) + scoped
   styles + body, NO seed, NO client bundle (so the page is server-rendered HTML with zero JS). charset +
   viewport are baseline-correct for ANY page (without a viewport a page renders desktop-width, zoomed out,
   on a phone), so they belong in the default. A handler that wants the app's fuller look passes its own
   template (an .mlx [Doc.ctx -> vnode]) — the app's own document: its [Doc.scripts] slot stays empty here
   (a form handler boots no bundle), unless the page rendered an island. *)
let default_template (ctx : Fur.Doc.ctx) : Fur.vnode =
  Fur.h "html"
    [ Fur.attr "lang" "en" ]
    [ Fur.h "head" []
        [ Fur.h "meta" [ Fur.attr "charset" "utf-8" ] [];
          Fur.h "meta" [ Fur.attr "name" "viewport"; Fur.attr "content" "width=device-width, initial-scale=1" ] [];
          Fur.Doc.head ctx; Fur.Doc.styles ctx ];
      Fur.h "body" [] [ Fur.Doc.outlet ctx; Fur.Doc.scripts ctx ] ]

(* render a component tree to a full HTML response via the SSR engine, STATIC (no JS/hydration).
   [~head] appends to the resolved Head metadata; [~styles] is inlined scoped CSS; [~template] is the
   document shell (default: {!default_template}). *)
(* [scope conn f] — run a handler's render [f] in its own per-request context (seed + Head isolation)
   with the request's URL state as ambient — the SAME a page reads during SSR: [Fur.query]
   / [Fur.query_params] see this request's query, [Fur.param] its path params, [Fur.Router.current_path]
   its path. A route-less router (a handler is not a routed app), activated per render (fiber-local). *)
(* the router [scope] made for this render — [html] reads its not-found mark, and only ever this one *)
let scoped_router : Fur.Router.t Fur.Per_render.key = Fur.Per_render.key ()

let at_the_address_of (conn : Conn.t) router =
  let q = Conn.query_string conn in
  Fur.Router.set_path router (if q = "" then Conn.path conn else Conn.path conn ^ "?" ^ q);
  Fur.Router.set_params router (Conn.path_params conn);
  Fur.Router.activate router

let scope ?of_app (conn : Conn.t) (f : unit -> 'a) : 'a =
  Fur.Data.with_context @@ fun () ->
  let router = match of_app with Some router -> Fur.Router.clone_for_render router | None -> Fur.Router.make () in
  Fur.Per_render.set scoped_router router;
  at_the_address_of conn router;
  f ()

(* Paw reads the address of a request, and Fur the same one for its pages, in the browser too. Neither knows the other, so this says that
   both read alike: a page that another rule than its own lets through is a hole in the wall. *)
let%fixture address () =
  let parts = [ "/"; "/"; "."; "%"; "%2F"; "%2e"; "%c3%bc"; "\xff"; "\u{fc}"; "+"; "admin"; ":id"; "*"; "*rest" ] in
  Hunt_prop.Gen.(map (String.concat "") (list_size (0 -- 8) (oneof [ oneof_list parts; string_size (0 -- 2) ])))

let%prop "Paw and Fur write a path, a name and its escapes alike" =
  Hunt_prop.agree ~count:1000 (address ())
    (fun s -> (Paw.Path.plain s, Paw.Path.encode s, Paw.Path.(utf_8 (decode ~plus:' ' s))))
    (fun s -> Fur.Url.(plain s, encode s, decode s))

let%prop "Paw and Fur say the same of a path below another one" =
  Hunt_prop.agree ~count:1000 Hunt_prop.Gen.(map (fun (s, t) -> Paw.Path.(plain s, plain (s ^ t))) (pair (address ()) (address ())))
    (fun (s, t) -> (Paw.Path.covers s t, Paw.Path.covers t s))
    (fun (s, t) -> (Fur.Url.covers s t, Fur.Url.covers t s))

let%prop "Paw and Fur read the same in the holes of a pattern" =
  Hunt_prop.agree ~count:1000 Hunt_prop.Gen.(pair (address ()) (map Paw.Path.plain (address ())))
    (fun (pattern, path) -> Paw.Pattern.read (Paw.Pattern.of_string pattern) (Paw.Path.split path))
    (fun (pattern, path) -> Fur.Matcher.match_one ~pattern path)

(* [respond conn html] — a page that has been rendered, or the one value of it that the browser asks for: the data of a
   component in it ({!Fur.Data.local}). A page with a status of its own is no page that has them: it says no, or what is
   wrong in a form. *)
let respond ?status (conn : Conn.t) html : Conn.t =
  match (status, Fur.Data.asked ("?" ^ Conn.query_string conn)) with
  | None, (_, Some key) -> (
    let headers = [ ("cache-control", "no-store") ] in
    match Conn.with_current conn (fun () -> Fur.Data.answer key) with
    | `Json (status, json) -> Conn.json ~status ~headers conn json
    | `Text (status, text) -> Conn.text ~status ~headers conn text)
  | _ -> Conn.html ?status conn html

(* The page is drawn already, and its layout gets it as its outlet. What both say for the <head> is the page's word: it is deeper. *)
type around = { app : Fur.Mount.t; pattern : string; further_in : (string * Fur.Router.page) list }

let around (app : Fur.Mount.t) ~within at = { app; pattern = Fur.Router.relativize app.base at; further_in = within }

(* a layout of a live app is one of the browser, too, and there it has what it has subscribed to *)
let by (app : Fur.Mount.t) : Drawing.by = if app.static then The_server else Both_sides

let within { app; pattern; further_in } conn body =
  let said = Fur.Head.(resolve (Fur.peek (sources ()))) in
  at_the_address_of conn (Fur.Router.with_page ~within:further_in pattern (fun () () -> Fur.raw body) app.router);
  let draw () = Drawing.during (by app) (fun () -> Fur.to_html (Fur.comp ~cid:"layout" app.root)) in
  let html = Conn.with_current conn (fun () -> Fur.Data.rendered ~same:true draw) in
  Fur.Head.use (fun () -> said);
  html

let page ?status ?(styles = "") ?(head = "") ?(template = default_template) ?script ?around conn body =
  (* a view that found no record ([Fur.not_found ()] — /import/<a batch that isn't there>) is a real 404,
     as a routed page is; an explicit [~status] wins *)
  let status =
    match (status, Fur.Per_render.get scoped_router) with
    | None, Some r when Fur.Router.rendered_not_found r -> Some 404
    | _ -> status
  in
  let body = match around with Some around -> within around conn body | None -> body in
  respond ?status conn (Fur.document (template (Fur.Doc.around ~head ~styles ?script body)))

let drawn ?status ?styles ?head ?template ?around ?lead (conn : Conn.t) view : Conn.t =
  let view = lazy (view ()) in
  let body =
    Conn.with_current conn @@ fun () ->
    Fur.Data.rendered ~same:true @@ fun () ->
    Drawing.during The_server @@ fun () ->
    let body = Fur.to_html (Lazy.force view) in
    match lead with Some f -> Fur.to_html (f ()) ^ body | None -> body
  in
  page ?status ?styles ?head ?template ?around conn body

let html ?status ?styles ?head ?template ?around ?lead conn view = drawn ?status ?styles ?head ?template ?around ?lead conn (fun () -> view)

(* what a handler answers when its record isn't there ({!Fur.Missing}): said plainly, in the handler's
   own template, with a 404 *)
exception Missing = Fur.Missing

let missing_view () =
  Fur.h "main" [ Fur.class_ "notfound" ]
    [ Fur.h "h1" [] [ Fur.text "Not found" ]; Fur.h "p" [] [ Fur.text "There is nothing here — or nothing for you." ];
      Fur.h "p" [] [ Fur.h "a" [ Fur.attr "href" "/" ] [ Fur.text "Back to the start" ] ] ]

type frame = { styles : string; template : Fur.Doc.ctx -> Fur.vnode; around : around option; missing : unit -> Fur.vnode }

let frame ?(styles = "") ?(template = default_template) ?around ?missing () =
  let missing = match missing with Some _ -> missing | None -> Option.map (fun page () -> Fur.comp ~cid:"missing" page) (Option.bind around (fun { app; _ } -> Fur.Router.not_found app.router)) in
  { styles; template; around; missing = Option.value missing ~default:missing_view }

let shown ?status ?lead { styles; template; around; _ } conn view = drawn ?status ~styles ~template ?around ?lead conn view

(* in the app as a whole: whose settings these would be is what is not there *)
let instead ~status frame conn view =
  let around = Option.map (fun around -> { around with pattern = "/*"; further_in = [] }) frame.around in
  shown ~status { frame with around } conn view

let not_there frame conn = instead ~status:404 frame conn frame.missing

let answering frame conn answer =
  scope ?of_app:(Option.map (fun { app; _ } -> app.router) frame.around) conn @@ fun () ->
  Conn.with_current conn @@ fun () -> try answer () with Missing -> not_there frame conn

let answer conn ~live ~plain : _ Fennec_fur_handler.Handler.outcome -> Conn.t = function
  | Render data -> live data
  | Html data -> plain data
  | Json json -> Conn.json conn json
  | Text text -> Conn.text conn text
  | Redirect url -> Conn.redirect conn url
  | Error status -> raise (Fennec_fur_handler.Refusal.Refused { status; headers = []; why = Paw.Http.reason_phrase status })

let given _ view = view

type 'p live = { name : string; script : string; codec : 'p Sift.t }

(* The payload goes along with the page, and [root] is around the view alone: that is what its bundle takes over. *)
let taken_over { styles; template; around; _ } { name; script; codec } ~view conn payload =
  let module Shared = Fennec_fur_handler.Handler in
  Shared.send codec ~name payload;
  (* the browser does not know the parameters of the route, so the first frame is without them as well *)
  Fur.Router.set_params (Fur.Router.current ()) [];
  let body = Fur.Data.rendered (fun () -> Drawing.during Both_sides (fun () -> Fur.to_html (view payload))) in
  page ~styles ~template ~script ?around conn (String.concat "" [ {|<div id="|}; Shared.root; {|">|}; body; "</div>" ])

let serve ?live frame ~load ~view conn =
  let plain data = shown frame conn (fun () -> view data) in
  let live = match live with Some live -> taken_over frame live ~view conn | None -> plain in
  answer conn ~live ~plain (load ())

(* answer a vnode FRAGMENT (no document shell) — partials / progressive swaps *)
let fragment ?status (conn : Conn.t) (view : Fur.vnode) : Conn.t = Conn.html ?status conn (Fur.to_html view)

(* redirect, optionally flashing a message into the session for the next page (post-redirect-get) *)
let redirect ?status ?flash ?alert (conn : Conn.t) (url : string) : Conn.t =
  let put key m conn = match m with Some m -> Session.set conn key m | None -> conn in
  Conn.redirect ?status (conn |> put "flash" flash |> put "alert" alert) url

(* read + clear one slot ("flash" | "alert") a prior {!redirect} set *)
let take (conn : Conn.t) key : Conn.t * string option =
  match Session.get conn key with Some m -> (Session.delete conn key, Some m) | None -> (conn, None)

let flash conn = take conn "flash"

(* a method-override hidden field so an HTML form (GET/POST only) can drive PUT/PATCH/DELETE (pair
   with [Paw.Method_override]) *)
let method_field (verb : string) : Fur.vnode =
  Fur.h "input" [ Fur.attr "type" "hidden"; Fur.attr "name" "_method"; Fur.attr "value" verb ] []

module H = Paw.Http

let%test "a view that found no record answers 404 — only inside its own scope, and ~status wins; else the status set before it" =
  let conn () = Conn.make (H.make_request ~meth:H.GET ~path:"/import/nope" ()) in
  let status_of conn = match Conn.resp conn with Some r -> r.H.status | None -> 0 in
  let missing () = Fur.not_found (); Fur.text "Not found" in
  let a = let c = conn () in status_of (scope c (fun () -> html c (missing ()))) in
  let b = let c = conn () in status_of (scope c (fun () -> html c (Fur.text "here"))) in
  let d = let c = conn () in status_of (scope c (fun () -> html ~status:410 c (missing ()))) in
  let e = status_of (html (conn ()) (Fur.text "outside any scope")) in
  let f = status_of (html (Conn.set_status 201 (conn ())) (Fur.text "made")) in
  a = 404 && b = 200 && d = 410 && e = 200 && f = 201

let%fixture contains hay needle =
  let nh = String.length hay and nn = String.length needle in
  let rec go i = if i + nn > nh then false else if String.sub hay i nn = needle then true else go (i + 1) in
  nn = 0 || go 0

let%test "the browser asks the page of a handler for the data of a component in it" =
  let ask ?status query_string =
    let c = Conn.make (H.make_request ~meth:H.GET ~path:"/" ~query_string ()) in
    let request () = match Conn.current () with Some c -> Conn.query_string c | None -> "none" in
    let view () = Fur.text (Fur.Data.value (Fur.Data.local "request" ~fallback:"…" (Fur.Data.Server_only.fn request))) in
    let { H.status; headers; body } = Option.get (Conn.resp (scope c (fun () -> html ?status c (view ())))) in
    (status, contains body "<html", List.assoc_opt "cache-control" headers, body)
  in
  let is_page expected (status, page, _, _) = page && status = expected in
  ask "fur-data=request" = (200, false, Some "no-store", "fur-data=request")
  && (match ask "fur-data=whose" with 404, false, Some "no-store", _ -> true | _ -> false)
  && is_page 200 (ask "q=1") && is_page 404 (ask ~status:404 "fur-data=request")

let%test "method_field emits the override input" = contains (Fur.to_html (method_field "DELETE")) {|name="_method"|}

let%fixture resp_body c = (Option.get (Conn.resp c)).H.body

let%test "html renders a static document: body present, NO seed/bundle script" =
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/" ()) in
  let out = resp_body (html c (Fur.h "main" [] [ Fur.h "h1" [] [ Fur.text "Hello" ] ])) in
  contains out "<!doctype html>" && contains out "<h1>Hello</h1>" && (not (contains out "<script")) && not (contains out "__FUR")

let%test "default shell carries charset + a responsive viewport (mobile-correct by default)" =
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/" ()) in
  let out = resp_body (html c (Fur.h "main" [] [])) in
  contains out {|charset="utf-8"|} && contains out {|name="viewport"|} && contains out "width=device-width"

let%test "html escapes interpolated text (no markup injection)" =
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/" ()) in
  not (contains (resp_body (html c (Fur.h "p" [] [ Fur.text "<script>x</script>" ]))) "<script>x")

let%test "a handler's view reads the request's query and path params, like a page" =
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/join/acme" ~query_string:"as=employer&x=1" ()) in
  let c = Conn.set_path_params c [ ("org", "acme") ] in
  let out = resp_body @@ scope c @@ fun () ->
  let view =
    Fur.h "p" []
      [ Fur.text (Option.value (Fur.query "as") ~default:"-"); Fur.text "|";
        Fur.text (Option.value (Fur.param "org") ~default:"-"); Fur.text "|"; Fur.text (Fur.Router.current_path (Fur.Router.current ())) ]
  in
  html c view in
  contains out "<p>employer|acme|/join/acme</p>"

let%test "what a component fetches is in the page of a handler, also when the view itself has asked for it" =
  let greeting name = Fur.Data.local name ~fallback:"…" (Fur.Data.Server_only.fn (fun () -> "hello " ^ name)) in
  let shown g () = Fur.text (Fur.Data.value g) in
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/" ()) in
  let out = resp_body (scope c (fun () -> let g = greeting "bear" in html c (Fur.h "main" [] [ Fur.comp ~cid:"bear" (fun () -> shown g); Fur.comp ~cid:"fox" (fun () -> shown (greeting "fox")) ]))) in
  contains out "hello bear" && contains out "hello fox" && not (contains out "…")

type%fixture greeting = { who : string }

let%fixture greeting () = Sift.(seal (record (fun who -> { who }) |> field (req "who" string) (fun g -> g.who)))

let%fixture served ?styles ?template ?(query_string = "") ?(is_live = true) ?(view = fun g -> Fur.h "h1" [] [ Fur.text ("Hi " ^ g.who) ]) load =
  let c = Conn.make (H.make_request ~meth:H.GET ~path:"/greet" ~query_string ()) in
  let live = if is_live then Some { name = "greet"; script = "/_apps/shop__greet/main.js"; codec = greeting () } else None in
  let frame = frame ?styles ?template () in
  let { H.status; body; _ } = Option.get (Conn.resp (answering frame c (fun () -> serve ?live frame ~load ~view c))) in
  (status, body)

let%test "a live page has its payload, its bundle and an element for it; the same page as HTML has none of them" =
  let extras = [ {|<div id="fur-page"><h1>Hi Ada</h1></div>|}; {|"handler:greet"|}; "/_apps/shop__greet/main.js" ] in
  let live = served (fun _ -> Render { who = "Ada" }) and plain = served (fun _ -> Html { who = "Ada" }) in
  fst live = 200 && List.for_all (contains (snd live)) ("charset" :: "viewport" :: extras)
  && fst plain = 200 && contains (snd plain) "<h1>Hi Ada</h1>" && not (List.exists (contains (snd plain)) extras)
  && served ~is_live:false (fun _ -> Render { who = "Ada" }) = plain

let%test "both have the styles and the document of their app" =
  let template ctx = Fur.h "html" [] [ Fur.h "body" [ Fur.attr "class" "den" ] [ Fur.Doc.styles ctx; Fur.Doc.outlet ctx; Fur.Doc.scripts ctx ] ] in
  List.for_all
    (fun load -> let page = snd (served ~styles:".den{color:red}" ~template load) in contains page {|class="den"|} && contains page ".den{color:red}")
    [ (fun _ -> Render { who = "Ada" }); (fun _ -> Html { who = "Ada" }); (fun _ -> raise Fur.Missing) ]

let%fixture mounted ?(base = "") ?not_found root =
  { Fur.Mount.base; root; router = Fur.Router.elsewhere "/p/:pack/members" (Fur.Router.make ~base ?not_found ()); document = default_template; app = "dens"; static = true }

let%test "the layout stands around a page, a live one, a refused one and what is not there, and the page has the last word in the head" =
  let layout () = Fur.Head.title "The dens"; fun () -> Fur.h "main" [] [ Fur.text (Fur.pathname ()); Fur.outlet () ] in
  let conn () = Conn.make (H.make_request ~meth:H.GET ~path:"/greet" ()) in
  let frame = frame ~around:(around (mounted layout) ~within:[] "/greet") () in
  let answer show = let c = conn () in let r = Option.get (Conn.resp (answering frame c (fun () -> show c))) in (r.H.status, r.H.body) in
  let shows (status, body) expected parts = status = expected && List.for_all (contains body) parts in
  let view g = Fur.Head.title ("Hi " ^ g.who); Fur.h "h1" [] [ Fur.text g.who ] in
  let live = { name = "greet"; script = "/x.js"; codec = greeting () } in
  let load () = Fennec_fur_handler.Handler.Render { who = "Ada" } in
  shows (answer (serve frame ~load ~view)) 200 [ "<main>/greet<h1>Ada</h1></main>"; ">Hi Ada</title>" ]
  && shows (answer (serve ~live frame ~load ~view)) 200 [ {|<main>/greet<div id="fur-page"><h1>Ada</h1></div></main>|}; ">Hi Ada</title>" ]
  && shows (answer (fun c -> shown ~status:422 ~lead:(fun () -> Fur.text "no: ") frame c (fun () -> view { who = "Ada" }))) 422 [ "<main>/greetno: <h1>Ada</h1></main>" ]
  && shows (answer (fun _ -> raise Fur.Missing)) 404 [ {|<main>/greet<main class="notfound">|}; ">The dens</title>" ]
  && fst (answer (fun c -> shown frame c (fun () -> Fur.not_found (); Fur.text "gone"))) = 404

let%test "for whom a page, its layout and what a form gets back are drawn; a load, and what is fetched for a component, are not drawing" =
  let seen = ref [] in
  let see who = seen := (who, Drawing.now ()) :: !seen in
  let layout () = see "layout"; fun () -> Fur.outlet () in
  let fetched () = see "fetched"; "" in
  let view _ = see "view"; Fur.comp ~cid:"part" (fun () -> see "part"; let v = Fur.Data.local "v" ~fallback:"" (Fur.Data.Server_only.fn fetched) in fun () -> Fur.text (Fur.Data.value v)) in
  let load () = see "load"; Fennec_fur_handler.Handler.Render { who = "Ada" } in
  let drawn ?live ~static () =
    seen := [];
    let c = Conn.make (H.make_request ~meth:H.GET ~path:"/greet" ()) in
    let frame = frame ~around:(around { (mounted layout) with static } ~within:[] "/greet") () in
    ignore (answering frame c (fun () -> serve ?live frame ~load ~view c));
    List.sort_uniq compare !seen
  in
  let both by layout : (string * Drawing.by option) list = [ ("fetched", None); ("layout", Some layout); ("load", None); ("part", Some by); ("view", Some by) ] in
  drawn ~static:true () = both The_server The_server && drawn ~static:false () = both The_server Both_sides
  && drawn ~live:{ name = "greet"; script = "/x.js"; codec = greeting () } ~static:false () = both Both_sides Both_sides

let%test "layouts further in stand around the page with their part of the address, and what is not there is so for the whole app" =
  let part name = Option.value (Fur.param name) ~default:"-" in
  let pack () () = Fur.h "section" [] [ Fur.text (part "pack"); Fur.outlet ~within:"/p/:pack" () ] in
  let settings () () = Fur.h "aside" [] [ Fur.text (Fur.p "/p/%s/members" (part "pack")); Fur.outlet ~within:"/p/:pack/settings" () ] in
  let lost () () = Fur.text "lost" in
  let layout () () = Fur.h "main" [] [ Fur.outlet () ] in
  let within = [ ("/p/:pack", pack); ("/p/:pack/settings", settings) ] in
  let answer load =
    let c = Conn.set_path_params (Conn.make (H.make_request ~meth:H.GET ~path:"/s/p/sand/settings/plan" ())) [ ("pack", "sand") ] in
    let frame = frame ~around:(around (mounted ~base:"/s" ~not_found:lost layout) ~within "/s/p/:pack/settings/plan") () in
    resp_body (answering frame c (fun () -> serve frame ~load ~view:(fun text -> Fur.text (text ^ Fur.p "/p/sand/members")) c))
  in
  contains (answer (fun () -> Render "plan")) "<main><section>sand<aside>/s/p/sand/membersplan/s/p/sand/members</aside></section></main>" && contains (answer (fun () -> raise Fur.Missing)) "<main>lost</main>"

let%test "what is not there is a 404 with a page, whoever says it" =
  let none _ = raise Fur.Missing in
  List.for_all
    (fun (status, page) -> status = 404 && contains page "<html" && not (contains page "/_apps/"))
    [ served none; served ~view:none (fun _ -> Render { who = "Ada" }); served ~view:none (fun _ -> Html { who = "Ada" }) ]

let%test "the other answers" =
  served (fun _ -> Json {|{"a":1}|}) = (200, {|{"a":1}|}) && served (fun _ -> Text "hi") = (200, "hi")
  && fst (served (fun _ -> Redirect "/login")) = 302 && (match served (fun _ -> Error 503) with _ -> false | exception Fennec_fur_handler.Refusal.Refused { status; _ } -> status = 503)

let%test "the data of a component is on the first frame of a live page, and in what goes along" =
  let greeting () = let g = Fur.Data.local "greeting" ~fallback:"…" (Fur.Data.Server_only.fn (fun () -> "from the server")) in fun () -> Fur.text (Fur.Data.value g) in
  let page = snd (served ~view:(fun _ -> Fur.comp ~cid:"greeting" greeting) (fun _ -> Render { who = "Ada" })) in
  contains page ">from the server<" && contains page {|"?fur-data=greeting":"from the server"|}
