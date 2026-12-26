(* Denhunt — the whole server. TWO endpoints: `web`, the board (public pages, the seeker's and the
   employer's), and `admin`, the moderators' desk. Both are static, server-rendered apps; everything that
   changes data is a plain POST into a workflow, and every page and button that is not public says itself who may,
   by the ONE policy (workflows/access.ml).

   The role matrix (the http suites prove every cell):

     route                              guest      seeker     employer   moderator
     /  /search  /job/:slug  /orgs/:slug  ✓          ✓          ✓          ✓
     report a den                       ✓          ✓          ✓          ✓
     /apply/:slug  /applications        → sign in  ✓          403        403
     /searches (+ save, forget)         → sign in  ✓          403        403
     /dashboard /post /org /listings/…  → sign in  403        ✓ (own)    403
     /cv/:id                            → sign in  403        ✓ (own)    403
     admin: everything                  → sign in  403        403        ✓ *)

module Pulse = Fennec.Pulse
module Accounts = Fennec.Accounts

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup;
    (* after static: a stylesheet never carries a session cookie *)
    Paw.Session.make ();
    Paw.Csrf.make () ]

(* ── the board ──────────────────────────────────────────────────────────────────────────────────── *)

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use (Accounts.sign_in_routes ~after_logout:"/" ())
  (* the form that posts a den changes one too *)
  |> Fennec.apps ~also:[ ("/listings/:id/edit", "/post") ] [ Pages.Routes.board ]

(* ── the moderators' desk ───────────────────────────────────────────────────────────────────────── *)

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.use (Accounts.sign_in_routes ())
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
