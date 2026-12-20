(* Denhunt — the whole server. TWO endpoints: `web`, the board (public pages, the seeker's and the
   employer's), and `admin`, the moderators' desk. Both are static, server-rendered apps; everything that
   changes data is a plain POST into a workflow, and every route that is not public sits behind a
   permission guard asking the ONE policy (workflows/access.ml).

   The role matrix this file wires (the http suites prove every cell):

     route                              guest      seeker     employer   moderator
     /  /search  /job/:slug  /orgs/:slug  ✓          ✓          ✓          ✓
     POST /job/:slug/report             ✓          ✓          ✓          ✓
     /apply/:slug  /applications        → sign in  ✓          403        403
     /searches (+ save, forget)         → sign in  ✓          403        403
     /dashboard /post /org /listings/…  → sign in  403        ✓ (own)    403
     /cv/:id                            → sign in  403        ✓ (own)    403
     admin: everything                  → sign in  403        403        ✓

   `fennec dev` discovers THIS file because it calls Fennec.serve (web → its port, admin → the next). *)

module Pulse = Fennec_pulse_app
module Conn = Paw.Conn
module Accounts = Fennec.Accounts

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup;
    (* after static: a stylesheet never carries a session cookie *)
    Paw.Session.make ();
    Paw.Csrf.make () ]

let uid c = Option.value (Accounts.user_id c) ~default:""
let param c k = Option.value (Conn.path_param c k) ~default:""
let enc = Paw.Http.percent_encode
let see_other c path = Conn.redirect ~status:303 c path
let status_word s = String.lowercase_ascii (Listing.status_label s)

(* ── the guards: one per face, all asking the same policy ────────────────────────────────────────── *)

let seekers = Accounts.require_permission ~redirect:"/login" Access.apply ()
let savers = Accounts.require_permission ~redirect:"/login" Access.save_search ()
let employers = Accounts.require_permission ~redirect:"/login" Access.post ()
let moderators = Accounts.require_permission ~redirect:"/login" Access.moderate ()

(* ── the employer's moves: one route, the state machine decides what is legal ─────────────────────── *)

let move_listing c =
  let id = param c "id" in
  let back q = see_other c ("/listings/" ^ id ^ "?" ^ q) in
  match Option.bind (Conn.body_param c "action") Transitions.of_slug with
  | Some a when Transitions.by_employer a -> (
    match Transitions.move (Transitions.User (uid c), id, a, "") with
    | l -> back ("done=" ^ enc ("Done — it is now " ^ status_word l.status))
    | exception Transitions.Illegal (s, _) -> back ("error=" ^ enc ("Not possible while it is " ^ status_word s))
    | exception (Transitions.Forbidden _ | Not_found) -> Conn.text ~status:404 c "Not found")
  | _ -> back ("error=" ^ enc "Unknown action")

(* editing is for the den's own employer — anyone else's den id is a 404 before the form ever renders *)
let own_den : Paw.t =
 fun c ->
  match Listing.find_one Listing.([%q id = param c "id"]) with
  | Some l when Access.owns (uid c) l.org -> c
  | _ -> Conn.text ~status:404 c "Not found"

(* ── the CV, back to the one employer who may read it (a 404 for everyone else) ──────────────────── *)

let cv c =
  match Applying.cv_for ~uid:(uid c) (param c "id") with
  | Some (a, bytes) ->
    Paw.download ~content_type:a.cv_type ~filename:a.cv_name bytes (Conn.set_header c "cache-control" "private, no-store")
  | None -> Conn.text ~status:404 c "Not found"

(* ── reports: anyone may flag a live den; a honeypot and a per-IP limit keep it from being a spam pipe ─ *)

let report_limit = Paw.Rate_limit.make ~capacity:5 ~per_second:(1. /. 60.) ()

let report c =
  let slug = param c "slug" in
  let thanks = see_other c ("/job/" ^ slug ^ "?reported=1") in
  if Option.value (Conn.body_param c "website") ~default:"" <> "" then thanks (* the honeypot: a bot, thanked *)
  else
    let reason = Option.value (Option.bind (Conn.body_param c "reason") Report.reason_of_slug) ~default:Report.Other in
    let detail = String.trim (Option.value (Conn.body_param c "detail") ~default:"") in
    let detail = if String.length detail > 600 then String.sub detail 0 600 else detail in
    match Reports.file (slug, reason, detail, uid c) with
    | _ -> thanks
    | exception Reports.Not_reportable -> see_other c ("/job/" ^ slug)

(* ── saved searches ───────────────────────────────────────────────────────────────────────────────── *)

let save_search c =
  let s = Finder.of_query (Option.value (Conn.body_param c "query") ~default:"") in
  if Finder.is_empty s then see_other c "/search"
  else
    match Alerts.save (uid c, s) with
    | _ -> see_other c ("/searches?done=" ^ enc "Saved — new matches come by email, once a day at most")
    | exception Alerts.Too_many_searches ->
      see_other c ("/searches?error=" ^ enc (Printf.sprintf "That's %d saved searches — forget one first" Alerts.max_per_seeker))

let forget_search c =
  Alerts.forget (uid c, param c "id");
  see_other c ("/searches?done=" ^ enc "Forgotten")

(* ── for search engines: every live den and every employer with one, dated; robots points at it ──── *)

let sitemap () =
  let live = Listing.where ~sort:Listing.([%sort published_at desc]) Listing.([%q status = Published]) in
  let orgs = List.sort_uniq compare (List.map (fun (l : Listing.t) -> l.org) live) in
  Paw.Sitemap.page ~changefreq:"hourly" "/" :: Paw.Sitemap.page ~changefreq:"hourly" "/search"
  :: List.map (fun (l : Listing.t) -> Paw.Sitemap.page ~modified:l.published_at ("/job/" ^ l.slug)) live
  @ List.filter_map (fun id -> Option.map (fun (o : Org.t) -> Paw.Sitemap.page ("/orgs/" ^ o.slug)) (Org.find_one Org.([%q id = id]))) orgs

let robots c =
  Conn.text c
    (String.concat "\n"
       [ "User-agent: *"; "Disallow: /apply/"; "Disallow: /applications"; "Disallow: /searches"; "Disallow: /dashboard";
         "Disallow: /post"; "Disallow: /org"; "Disallow: /listings/"; "Disallow: /cv/"; "Disallow: /login"; "Disallow: /join";
         "Sitemap: " ^ Paw.Url.absolute "/sitemap.xml"; "" ])

(* ── the board ──────────────────────────────────────────────────────────────────────────────────── *)

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use (Paw.under [ "/apply"; "/applications" ] seekers)
  |> Paw.use (Paw.under [ "/searches" ] savers)
  |> Paw.use (Paw.under [ "/dashboard"; "/post"; "/org"; "/listings"; "/cv" ] employers)
  (* a CV may be up to 2 MB; the whole application form is cut off past 2.5 MB before it is parsed *)
  |> Paw.use (Paw.under [ "/apply" ] (Paw.Body_limit.make ~max_bytes:(Applying.max_cv + (512 * 1024)) ()))
  |> Paw.get "/sitemap.xml" (Paw.Sitemap.serve sitemap)
  |> Paw.get "/robots.txt" robots
  |> Paw.post "/job/:slug/report" (Paw.seq [ report_limit; report ])
  |> Paw.post "/searches" save_search
  |> Paw.post "/searches/:id/delete" forget_search
  |> Paw.post "/listings/:id/move" move_listing
  |> Paw.get "/cv/:id" cv
  |> Paw.form "/join" Dh_handlers.Join.serve
  |> Paw.form "/org" Dh_handlers.Org_profile.serve
  |> Paw.form "/post" Dh_handlers.Post_listing.serve
  |> Paw.form "/listings/:id/edit" (Paw.seq [ own_den; Dh_handlers.Post_listing.serve ])
  |> Paw.form "/apply/:slug" Dh_handlers.Apply.serve
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/" ())
  |> Paw.app (Fur_ssr.handler ~styles:Dh_styles.css ~mounts:[ Board_app.Routes.mount ])

(* ── the moderators' desk ───────────────────────────────────────────────────────────────────────── *)

(* everything but the sign-in page is the moderators' *)
let desk_only : Paw.t = fun c -> match Conn.path c with "/login" -> c | _ -> moderators c

let dismiss c =
  match Reports.dismiss (uid c, param c "id") with
  | () -> see_other c ("/?done=" ^ enc "Reports dismissed — the den stays up")
  | exception Transitions.Forbidden _ -> Conn.text ~status:403 c "Forbidden"

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.use desk_only
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/login" ())
  |> Paw.post "/listings/:id/dismiss" dismiss
  |> Paw.form "/listings/:id" Dh_handlers.Review.serve
  |> Paw.app (Fur_ssr.handler ~styles:Dh_styles.css ~mounts:[ Moderation_app.Routes.mount ])

(* runs once at boot: link every workflow (so the expiry + digest crons register), and — in development
   only — the demo board (seed/demo.ml: a moderator, an employer, a seeker, a dozen dens). A production
   board starts empty; its first moderator is made by the operator on the box:
     echo "$PW" | ./server accounts create warden --role moderator *)
let setup () =
  Pulse.install ();
  Wiring.link ();
  if Paw.Dev_proto.is_dev () then Demo.seed ()

let () =
  Fennec.serve
    ~accounts:{ Accounts.defaults with rbac = Some Access.policy }
    ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ())
    [ web; admin ]
