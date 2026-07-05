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

(* the ONE realtime channel: a DDP websocket at /ddp. The press pages subscribe to the "articles"
   publication and read it live (SSR-populated for the first paint, then live over the socket). *)
let realtime_ddp = Pulse.serve_ddp ~path:"/ddp" ()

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

(* ── the public magazine (press) — anonymous, every page server-rendered from the collection ────────── *)
let web =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use realtime_ddp
  |> Paw.get "/feed.xml" feed_xml
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Press_app.Routes.mount ])

(* ── the author's desk (admin) — login-gated; the write routes live here ─────────────────────────────

   Authoring is server-rendered forms (POST → validate → write → redirect), not client methods: a content
   desk is classic form-over-data, and keeping the writes here means the ONE place that mutates articles is
   auditable at a glance. Every write validates against Article's $jsonSchema on insert, so a bad edit can
   never land. *)

let now_stamp () =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

(* SLUG-FOREVER: generate once from the title; on edit we keep the existing slug, never regenerate. *)
let slugify (title : string) : string =
  let parts = ref [] and cur = Buffer.create 16 in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char cur c
      else if Buffer.length cur > 0 then (parts := Buffer.contents cur :: !parts; Buffer.clear cur))
    title;
  if Buffer.length cur > 0 then parts := Buffer.contents cur :: !parts;
  match String.concat "-" (List.rev !parts) with "" -> "untitled" | s -> s

let all_admin () : Article.t list = Pulse.all Article.collection
let find_slug (slug : string) : Article.t option = List.find_opt (fun (a : Article.t) -> a.slug = slug) (all_admin ())

(* ensure a NEW slug is unique (slug is the permanent key); append -2, -3, … if taken *)
let unique_slug (base : string) : string =
  let rec go n =
    let cand = if n = 1 then base else Printf.sprintf "%s-%d" base n in
    if find_slug cand = None then cand else go (n + 1)
  in
  go 1

let g c k = String.trim (Option.value (Conn.body_param c k) ~default:"")

(* create OR update (edit carries a hidden [slug]; new does not). Remove-then-insert keyed by slug keeps
   the write path a single validated insert — the toy scale makes this the simplest correct thing. *)
let do_save c =
  let title = g c "title" in
  if title = "" then Conn.redirect c "/new"
  else begin
    let body = g c "body" and hero = g c "hero" and author = (match g c "author" with "" -> "vera" | a -> a) in
    let tags =
      g c "tags" |> String.split_on_char ',' |> List.map String.trim |> List.filter (fun t -> t <> "")
    in
    let draft = g c "draft" = "true" in
    let prior = match g c "slug" with "" -> None | s -> find_slug s in
    let published_at =
      if draft then ""
      else match prior with Some (p : Article.t) when p.published_at <> "" -> p.published_at | _ -> now_stamp ()
    in
    (match prior with
     | Some (p : Article.t) ->
       (* edit: keep the permanent slug + _id; [save] updates in place *)
       ignore (Pulse.save Article.collection { p with title; body; tags; author; hero; published_at; draft })
     | None ->
       let slug = unique_slug (slugify title) in
       ignore (Pulse.create Article.collection { Article.id = ""; slug; title; body; tags; author; hero; published_at; draft }));
    Conn.redirect c "/"
  end

(* one-click publish / unpublish from the article list — flip [draft], stamping a publish time the first
   time an article goes live *)
let set_draft c slug ~draft =
  (match find_slug slug with
   | Some (a : Article.t) ->
     let published_at = if draft then "" else if a.published_at <> "" then a.published_at else now_stamp () in
     ignore (Pulse.save Article.collection { a with draft; published_at })
   | None -> ());
  Conn.redirect c "/"

let do_delete c slug =
  (match find_slug slug with Some (a : Article.t) -> Pulse.delete Article.collection a | None -> ());
  Conn.redirect c "/"

let slug_of c = Option.value (Conn.param c "slug") ~default:""

(* The desk gate is HTTP Basic auth in the MATCHED phase (like examples/site's admin): it fires only when
   a real route matched — the desk pages OR a write route — never on a 404, and the browser prompts once
   then remembers. Simple + right for a single-author toy; a multi-author app would swap in the Accounts
   session login. Demo credentials: vera / correct-horse. *)
let admin =
  Paw.endpoint ~name:"admin" ~hosts:[ "admin.localhost" ] ()
  |> Paw.pipe common
  |> Paw.post "/save" do_save
  |> Paw.post "/publish/:slug" (fun c -> set_draft c (slug_of c) ~draft:false)
  |> Paw.post "/unpublish/:slug" (fun c -> set_draft c (slug_of c) ~draft:true)
  |> Paw.post "/delete/:slug" (fun c -> do_delete c (slug_of c))
  |> Paw.app (Fur_ssr.handler ~styles:Paper_styles.css ~mounts:[ Desk_app.Routes.mount ])
  |> Paw.use_matched (Paw.Basic_auth.make ~username:"vera" ~password:"correct-horse" ~realm:"The Burrow Post Desk" ())

(* seed a living magazine on first boot (seed-if-empty; the dev DB is durable, so this runs once) + PUBLISH
   the articles for the live press. The publication's server-side [~where] drops drafts REGARDLESS of any
   client-supplied params, so a draft can NEVER cross the wire — the drafts-never-leak boundary, enforced
   here rather than trusted to each page. It wires both the live DDP cursor AND the flicker-free SSR seed. *)
let setup () =
  if Pulse.all Article.collection = [] then
    List.iter (fun a -> ignore (Pulse.insert Article.collection a)) Seed.articles;
  Pulse.publish Article.collection ~where:(fun _params -> Article.([%q draft = false]))

let () = Fennec.serve ~on_start:(fun ~sw:_ ~sleep:_ ~net:_ -> setup ()) [ web; admin ]
