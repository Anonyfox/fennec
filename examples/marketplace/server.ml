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
     admin: everything                  → sign in  403        403        ✓ *)

module Pulse = Fennec.Pulse
module Conn = Paw.Conn
module Accounts = Fennec.Accounts

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup;
    (* after static: a stylesheet never carries a session cookie *)
    Paw.Session.make ();
    Paw.Csrf.make () ]

let param c k = Option.value (Conn.path_param c k) ~default:""
(* POST → redirect → GET, the outcome riding in the flash: the notice, or the alert *)
let see_other ?flash ?alert c path = Fennec.Fur.Handler.redirect ~status:303 ?flash ?alert c path
let status_word s = String.lowercase_ascii (Listing.status_label s)

(* ── the guards: one per face, all asking the same policy ────────────────────────────────────────── *)

let seekers = Accounts.require_permission ~redirect:"/login" Access.apply ()
let savers = Accounts.require_permission ~redirect:"/login" Access.save_search ()
let employers = Accounts.require_permission ~redirect:"/login" Access.post ()

(* ── the employer's moves: one route, the state machine decides what is legal ─────────────────────── *)

let move_listing c =
  let id = param c "id" in
  let back ?flash ?alert () = see_other ?flash ?alert c ("/listings/" ^ id) in
  match Option.bind (Conn.body_param c "action") Transitions.of_slug with
  | Some a when Transitions.by_employer a -> (
    match Transitions.move (Transitions.User (Accounts.signed_in ~conn:c ())) id a "" with
    | l -> back ~flash:("Done — it is now " ^ status_word l.status) ()
    | exception Transitions.Illegal (s, _) -> back ~alert:("Not possible while it is " ^ status_word s) ())
  | _ -> back ~alert:"Unknown action" ()

(* editing is for the den's own employer — anyone else's den id is a 404 before the form ever renders *)
let own_den : Paw.t =
 fun c ->
  match Listing.find_one Listing.([%q id = param c "id"]) with
  | Some l when Access.owns (Accounts.signed_in ~conn:c ()) l.org -> c
  | _ -> Fennec.not_found ()

(* ── reports: anyone may flag a live den; a honeypot and a per-IP limit keep it from being a spam pipe ─ *)

let report_limit = Paw.Rate_limit.make ~capacity:5 ~per_second:(1. /. 60.) ()

let report c =
  let slug = param c "slug" in
  let thanks = see_other c ("/job/" ^ slug ^ "?reported=1") in
  if Option.value (Conn.body_param c "website") ~default:"" <> "" then thanks (* the honeypot: a bot, thanked *)
  else
    let reason = Option.value (Option.bind (Conn.body_param c "reason") Report.reason_of_slug) ~default:Report.Other in
    (* a guest may report too: the report's reporter is then "" *)
    match Reports.file slug reason (Fennec.Fur.Form.submitted c "detail") (Option.value (Accounts.me ~conn:c ()) ~default:"") with
    | _ -> thanks
    | exception Reports.Not_reportable -> see_other c ("/job/" ^ slug)

(* ── saved searches ───────────────────────────────────────────────────────────────────────────────── *)

let save_search c =
  let s = Finder.of_query (Option.value (Conn.body_param c "query") ~default:"") in
  if Finder.is_empty s then see_other c "/search"
  else
    match Alerts.save (Accounts.signed_in ~conn:c ()) s with
    | _ -> see_other ~flash:"Saved — new matches come by email, once a day at most" c "/searches"
    | exception Alerts.Too_many_searches ->
      see_other ~alert:(Printf.sprintf "That's %d saved searches — forget one first" Alerts.max_per_seeker) c "/searches"

let forget_search c =
  Alerts.forget (Accounts.signed_in ~conn:c ()) (param c "id");
  see_other ~flash:"Forgotten" c "/searches"

(* ── the board ──────────────────────────────────────────────────────────────────────────────────── *)

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use (Paw.under [ "/apply"; "/applications" ] seekers)
  |> Paw.use (Paw.under [ "/searches" ] savers)
  |> Paw.use (Paw.under [ "/dashboard"; "/post"; "/org"; "/listings"; "/cv" ] employers)
  (* a CV may be up to 2 MB; the whole application form is cut off past 2.5 MB before it is parsed *)
  |> Paw.use (Paw.under [ "/apply" ] (Paw.Body_limit.make ~max_bytes:(Applying.max_cv + (512 * 1024)) ()))
  |> Paw.post "/job/:slug/report" (Paw.seq [ report_limit; report ])
  |> Paw.post "/searches" save_search
  |> Paw.post "/searches/:id/delete" forget_search
  |> Paw.post "/listings/:id/move" move_listing
  (* the form that posts a den changes one too *)
  |> Paw.form "/listings/:id/edit" (Paw.seq [ own_den; Pages.Board.Post.serve ])
  |> Paw.use (Accounts.sign_in_routes ~after_logout:"/" ())
  |> Fennec.apps [ Pages.Routes.board ]

(* ── the moderators' desk ───────────────────────────────────────────────────────────────────────── *)

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  (* everything but the sign-in page is the moderators' *)
  |> Paw.use (Accounts.gate ~permission:Access.moderate ())
  |> Fennec.apps [ Pages.Routes.moderation ]

(* runs once at boot: link every workflow (so the expiry + digest crons register), and — in development
   only — the demo board (seed/demo.ml: a moderator, an employer, a seeker, a dozen dens). A production
   board starts empty; its first moderator is made by the operator on the box:
     echo "$PW" | ./server accounts create warden --role moderator *)
let setup () =
  if Fennec.is_dev then Demo.seed ()

let () =
  Fennec.serve
    ~on_start:setup
    [ web; admin ]
