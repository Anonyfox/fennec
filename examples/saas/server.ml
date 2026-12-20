(* Packboard — the whole server. TWO endpoints:

     web   the marketing face (site_app: the pitch, the pricing) — public, static, indexable;
     app   the product (app.localhost in development): sign-in and signup, the invite link, onboarding,
           the settings pages (form handlers), and under /p the live board (tool_app, an SPA on the socket).

   The tenancy guard (Scoped.paw) owns every /p/<pack>/… route: a pack you aren't in is a 404 — never a
   403, which would confirm it exists. The alpha's pages additionally ask the ONE policy for
   pack.manage. The live board's reads are the pack-scoped publications below (Scoped.publish — the only
   way a pack's data reaches a browser); its writes are the methods in web/methods.

     route                               guest        scout     builder   alpha     not in the pack
     /login /signup /invite/<token>       ✓            ✓         ✓         ✓         ✓
     /  /new  /me                         → sign in    ✓         ✓         ✓         ✓
     /p/<pack>  /b/<board>  /members      → sign in    ✓         ✓         ✓         404
     /p/<pack>/settings /upgrade /danger  → sign in    403       403       ✓         404
     board methods (move, add, edit …)    refused      refused   ✓         ✓         "Not found"

   `fennec dev` discovers THIS file because it calls Fennec.serve (web → its port, app → the next). *)

module Pulse = Fennec_pulse_app
module Conn = Paw.Conn
module Accounts = Fennec.Accounts
module Handler = Fennec.Fur.Handler

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

let uid c = Option.value (Accounts.user_id c) ~default:""
let param c k = Option.value (Conn.path_param c k) ~default:""
let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* ── the marketing face ─────────────────────────────────────────────────────────────────────────── *)

let robots c =
  Conn.text c (String.concat "\n" [ "User-agent: *"; "Allow: /"; "Sitemap: " ^ Paw.Url.absolute ~endpoint:"web" "/sitemap.xml"; "" ])

let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.get "/sitemap.xml" (Paw.Sitemap.serve (fun () -> [ Paw.Sitemap.page ~changefreq:"weekly" "/" ]))
  |> Paw.get "/robots.txt" robots
  |> Paw.app (Fur_ssr.handler ~styles:Pb_styles.css ~mounts:[ Site_app.Routes.mount ])

(* ── the app ────────────────────────────────────────────────────────────────────────────────────── *)

(* everything but the ways in needs a signed-in person *)
let signed_in =
  let guard = Accounts.require_user ~redirect:"/login" () in
  fun c ->
    match Conn.path c with
    | "/login" | "/signup" | "/robots.txt" -> c
    | p when starts_with "/invite/" p -> c
    | _ -> guard c

(* the alpha's pages: the pack's profile, its plan, the danger zone *)
let alpha_only =
  let guard = Accounts.require_org ~permission:"pack.manage" () in
  fun c ->
    match String.split_on_char '/' (Conn.path c) with
    | [ ""; "p"; _; ("settings" | "upgrade" | "danger") ] -> guard c
    | _ -> c

let back c pack = Handler.redirect c ("/p/" ^ pack ^ "/members")

(* the members table's row actions — each a POST the workflows re-check *)
let set_role c =
  let pack = param c "pack" in
  match Option.bind (Conn.body_param c "role") Mate.role_of_slug with
  | None -> back c pack
  | Some role -> (
    match Team.set_role (uid c, pack, param c "user", role) with
    | m -> Handler.redirect ~flash:(m.handle ^ " is now " ^ Mate.role_label role) c ("/p/" ^ pack ^ "/members")
    | exception Team.Last_alpha -> Handler.redirect ~flash:"The pack needs an alpha — make someone else alpha first" c ("/p/" ^ pack ^ "/members")
    | exception Scoped.Denied why -> Conn.text ~status:403 c why
    | exception Scoped.Hidden -> Conn.html ~status:404 c Scoped.not_found_page)

let remove c =
  let pack = param c "pack" and target = param c "user" in
  match Team.remove (uid c, pack, target) with
  | _ when target = uid c -> Handler.redirect ~flash:"You left the pack" c "/"
  | m -> Handler.redirect ~flash:(m.handle ^ " is out of the pack") c ("/p/" ^ pack ^ "/members")
  | exception Team.Last_alpha -> Handler.redirect ~flash:"The pack needs an alpha — make someone else alpha first" c ("/p/" ^ pack ^ "/members")
  | exception Scoped.Denied why -> Conn.text ~status:403 c why
  | exception Scoped.Hidden -> Conn.html ~status:404 c Scoped.not_found_page

let invite_action f c =
  let pack = param c "pack" in
  match List.find_opt (fun (i : Accounts.Org.invite) -> i.id = param c "id") (Team.pending pack) with
  | None -> back c pack
  | Some i -> (
    match f (uid c) pack i with
    | flash -> Handler.redirect ~flash c ("/p/" ^ pack ^ "/members")
    | exception Scoped.Denied why -> Conn.text ~status:403 c why
    | exception Scoped.Hidden -> Conn.html ~status:404 c Scoped.not_found_page)

let revoke = invite_action (fun uid pack i -> Team.revoke (uid, pack, i.id); "Invite to " ^ i.email ^ " withdrawn")

(* a resend IS an invite to the same address: the pending one is replaced — a fresh link, the old one dead *)
let resend =
  invite_action (fun uid pack i ->
      let role = Option.value (Access.role_of_name i.role) ~default:Mate.Scout in
      ignore (Team.invite (uid, pack, i.email, role));
      "Invite sent to " ^ i.email ^ " again")

(* the app's front door: your first pack, or founding one *)
let home c =
  match Packs.of_user (uid c) with p :: _ -> Conn.redirect c ("/p/" ^ p.id) | [] -> Conn.redirect c "/new"

let app =
  Paw.endpoint ~name:"app" ~hosts:[ "app.localhost" ] ()
  |> Paw.pipe common
  (* after static: a stylesheet never carries a session cookie *)
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  |> Paw.get "/robots.txt" (fun c -> Conn.text c "User-agent: *\nDisallow: /\n")
  |> Paw.use signed_in
  |> Paw.use Scoped.paw
  |> Paw.use alpha_only
  |> Paw.use (Pulse.serve_ddp ~path:"/ddp" ())
  |> Paw.get "/" home
  |> Paw.get "/p" (fun c -> Conn.redirect c "/")
  |> Paw.form "/signup" Pb_handlers.Signup.serve
  |> Paw.form "/invite/:token" Pb_handlers.Invite.serve
  |> Paw.form "/new" Pb_handlers.New_pack.serve
  |> Paw.form "/me" Pb_handlers.Me.serve
  |> Paw.form "/p/:pack/welcome" Pb_handlers.Welcome.serve
  |> Paw.form "/p/:pack/members" Pb_handlers.Members.serve
  |> Paw.form "/p/:pack/settings" Pb_handlers.Pack_settings.serve
  |> Paw.form "/p/:pack/upgrade" Pb_handlers.Upgrade.serve
  |> Paw.form "/p/:pack/danger" Pb_handlers.Danger.serve
  |> Paw.post "/p/:pack/members/:user/role" set_role
  |> Paw.post "/p/:pack/members/:user/remove" remove
  |> Paw.post "/p/:pack/invites/:id/revoke" revoke
  |> Paw.post "/p/:pack/invites/:id/resend" resend
  |> Paw.use (Accounts.password_login_paw ~path:"/login" ~success:"/" ~error:"/login?error=1" ())
  |> Paw.use (Accounts.logout_paw ~path:"/logout" ~success:"/login" ())
  |> Paw.app (Fur_ssr.handler ~styles:Pb_styles.css ~mounts:[ Tool_app.Routes.mount; Door_app.Routes.mount ])

(* ── the live board's reads: every one pack-scoped, through the one accessor ───────────────────────── *)

let board_of = function Bson.String b :: _ -> b | _ -> ""

let publications () =
  (* your own packs — the switcher; by membership, straight from accounts *)
  Pulse.publish Pack.collection ~name:"packs.mine" ~where:(fun ~user_id _ ->
      match user_id with
      | None -> Scoped.nothing
      | Some uid ->
        let ids = List.map (fun (p : Pack.t) -> Bson.String p.id) (Packs.of_user uid) in
        [ Filter.raw (Bson.doc [ ("_id", Bson.doc [ ("$in", Bson.array ids) ]) ]) ]);
  Scoped.publish ~name:"pack.mates" Mate.collection (fun ~pack _ -> Mate.([%q pack = pack]));
  Scoped.publish ~name:"pack.boards" Board.collection (fun ~pack _ -> Board.([%q pack = pack]));
  Scoped.publish ~name:"board.columns" Column.collection (fun ~pack rest -> let b = board_of rest in Column.([%q pack = pack && board = b]));
  Scoped.publish ~name:"board.cards" Card.collection (fun ~pack rest -> let b = board_of rest in Card.([%q pack = pack && board = b]));
  Scoped.publish ~name:"board.activity" Activity.collection ~sort:Activity.([%sort at desc]) ~limit:(fun _ -> 30)
    (fun ~pack rest -> let b = board_of rest in Activity.([%q pack = pack && board = b]));
  Scoped.publish ~name:"board.presence" Presence.collection (fun ~pack rest -> let b = board_of rest in Presence.([%q pack = pack && board = b]))

(* runs once at boot: link every workflow (the feed's reactions, the Monday cron), the publications, the
   presence sweep — and, in development only, the demo packs (seed/demo.ml) *)
let setup () =
  Pulse.install ();
  Wiring.link ();
  publications ();
  Pulse.Schedule.every 15. ~name:"presence.sweep" (fun () ->
      let cutoff = Pulse.Schedule.now () -. Presence.ttl in
      ignore (Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff])));
  if Paw.Dev_proto.is_dev () then Demo.seed ()

let () =
  Fennec.serve
    ~accounts:Access.accounts
    ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ())
    [ web; app ]
