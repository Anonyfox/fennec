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

(* the form that posts a den changes one too *)
let web = Fennec.endpoint "web" ~also:[ ("/listings/:id/edit", "/post") ] [ Routes.board ]
let admin = Fennec.endpoint "admin" ~hosts:[ "admin.localhost" ] [ Routes.moderation ]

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
