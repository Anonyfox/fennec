(* The Burrow Post — the whole server. TWO endpoints: `web`, the public magazine (anonymous, cacheable,
   SEO'd — the `press` app), and `admin`, the author's desk behind a login (the `desk` app + the write
   routes). Paw is the HTTP toolkit, re-exported by fennec — used directly.

   `fennec dev` discovers THIS file because it calls Fennec.serve. In dev each endpoint gets its own port
   (web → 9134, admin → 9135); in prod they are selected by Host. *)

module Pulse = Fennec_pulse_app
module Conn = Paw.Conn

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the ONE realtime channel: the DDP websocket (at Pulse's default path, where the browser looks). The press pages subscribe to the "articles"
   publication and read it live (SSR-populated for the first paint, then live over the socket). *)
let realtime_ddp = Pulse.serve_ddp ()

(* ── syndication: a hand-built RSS 2.0 feed at /feed.xml (≈30 lines, no dep) ─────────────────────────
   Absolute URLs (built from the request host, so it is correct behind any domain), RFC-822 dates, the
   right Content-Type, and a short cache window. The SAME published funnel the pages use — drafts never
   syndicate. Per-tag feeds would be a one-liner ([published |> filter tag]); left out to stay minimal. *)
let published () : Article.t list =
  Pulse.all Article.collection
  |> List.filter (fun (a : Article.t) -> not a.draft)
  |> List.sort (fun (a : Article.t) b -> compare b.published_at a.published_at)

let escape_xml (s : string) : string =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '\'' -> Buffer.add_string b "&apos;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let feed_xml c =
  let base = Conn.scheme c ^ "://" ^ Conn.host c in
  let item (a : Article.t) =
    let url = base ^ "/post/" ^ a.slug in
    Printf.sprintf
      "<item><title>%s</title><link>%s</link><guid isPermaLink=\"true\">%s</guid><pubDate>%s</pubDate><description>%s</description></item>"
      (escape_xml a.title) url url (Dates.rfc822 a.published_at) (escape_xml (Markdown.excerpt ~words:40 a.body))
  in
  let items = published () |> List.filteri (fun i _ -> i < 20) |> List.map item |> String.concat "\n" in
  let xml =
    Printf.sprintf
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
       <rss version=\"2.0\"><channel>\n\
       <title>The Burrow Post</title>\n<link>%s/</link>\n\
       <description>news from under the sand</description>\n%s\n</channel></rss>\n"
      base items
  in
  (* Http.respond sets the content-type ONCE (Paw.text would leave its default text/plain in place too) *)
  Paw.respond
    (Paw.Http.respond ~content_type:"application/rss+xml; charset=utf-8" ~headers:[ ("cache-control", "max-age=1800") ] xml)
    c

(* ── the public magazine (press) — anonymous, every page server-rendered from the collection ──────────
   Declared anonymous: the author's cookie may well reach it (one cookie domain), yet every page, and the
   socket each page opens, sees exactly what a stranger sees — and stays cacheable. *)
let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use realtime_ddp
  |> Paw.get "/feed.xml" feed_xml
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Press_app.Routes.mount ])
  |> Fennec.anonymous

(* ── the author's desk (admin) — login-gated; writes go through AUTHORIZED METHODS ───────────────────

   The desk is a client app. The editor and the row actions call the save_article / set_draft /
   delete_article methods (web/methods/) over the same DDP socket; each method's [let%authorize] guard
   requires the signed-in author (the ambient Pulse.user_id ()). So the DDP connection's identity — not a route guard —
   authorizes a write, and an anonymous socket can never mutate (nor can the public press's socket, which
   is anonymous). [Accounts.gate] below still gates the desk PAGES so an anonymous browser is bounced to
   /login. Every write validates against Article's $jsonSchema on insert, so a bad edit can never land. *)

(* The desk uses the Accounts SESSION login (not Basic auth): signing in sets the signed session cookie,
   which the DDP websocket paw threads into every method + publication as [user_id]. THAT is what makes
   the authorized `articles` publication send this socket the drafts — an anonymous socket only ever sees
   published articles. The sign-in page is the desk's own (web/apps/desk/login.mlx). Demo credentials:
   vera / correct-horse. *)
module Accounts = Fennec.Accounts

let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  (* after static: a stylesheet never carries a session cookie *)
  |> Paw.pipe [ Paw.Session.make (); Paw.Csrf.make () ]
  (* every desk page but the sign-in needs the author; it also signs in (POST /login) and out *)
  |> Paw.use (Accounts.gate ())
  |> Paw.use realtime_ddp   (* the desk's OWN live socket — authenticated by the session cookie *)
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Desk_app.Routes.mount ])

(* seed a living magazine on first boot (seed-if-empty; the dev DB is durable, so this runs once) + PUBLISH
   the articles for the live press. The publication's server-side [~where] drops drafts REGARDLESS of any
   client-supplied params, so a draft can NEVER cross the wire — the drafts-never-leak boundary, enforced
   here rather than trusted to each page. It wires both the live DDP cursor AND the flicker-free SSR seed. *)
let setup () =
  if Pulse.all Article.collection = [] then
    List.iter (fun a -> ignore (Pulse.insert Article.collection a)) Seed.articles;
  (* ONE authorized publication. The desk author's authenticated socket (user_id = Some) receives EVERY
     article — drafts included, live; an anonymous press reader (user_id = None) receives ONLY published
     ones. So drafts are live on the desk yet can never reach a public client — the press is declared
     anonymous, so neither its HTML nor its socket is ever the author's. The drafts-never-leak boundary,
     enforced by identity. *)
  Pulse.publish Article.collection
    ~where:(fun ~user_id _params ->
      match user_id with Some _ -> [] | None -> Article.([%q draft = false]));
  (* the demo author (idempotent — a duplicate on re-run is ignored). A real app never ships a fixed one. *)
  ignore
    (Accounts.create_user (Accounts.current ()) ~username:"vera" ~email:"vera@burrowpost.example"
       ~password:"correct-horse" ())

let () =
  Fennec.serve ~on_start:setup [ web; admin ]
