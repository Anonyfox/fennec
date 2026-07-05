(* The Burrow Post — the whole server (content/publication archetype; see CONCEPT.md). TWO endpoints:
   `web`, the public magazine (anonymous, cacheable, SEO'd — the `press` app), and `admin`, the author's
   desk behind a login (the `desk` app). Paw is the HTTP toolkit, re-exported by fennec — used directly.

   `fennec dev` discovers THIS file because it calls Fennec.serve. In dev each endpoint gets its own port;
   in prod they are selected by Host. *)

module Pulse = Fennec_pulse_app

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the public magazine — anonymous, every page server-rendered from the articles collection *)
let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Press_app.Routes.mount ])

(* the author's desk — its own host; the login gate + write routes arrive with L3 *)
let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Desk_app.Routes.mount ])

(* seed a living magazine on first boot (seed-if-empty; the dev DB is durable, so this runs once). Every
   insert validates against Article's $jsonSchema — an invalid seed article could not be written. *)
let setup () =
  if Pulse.all Article.collection = [] then
    List.iter (fun a -> ignore (Pulse.insert Article.collection a)) Seed.articles

let () = Fennec.serve ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ()) [ web; admin ]
