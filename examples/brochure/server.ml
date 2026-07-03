(* Sandpaw Coffee — the whole server (brochure archetype; see CONCEPT.md). ONE endpoint: a shared paw
   pipeline (logging + security headers + the assembled static web root) and the SSR-rendered main app
   (Fur_ssr.handler), which the browser hydrates for the one client island. `fennec dev` discovers THIS
   file because it calls Fennec.serve. Paw is the HTTP toolkit, re-exported by fennec — used directly. *)

(* the shared pipeline: path normalization (collapse `//`, drop a trailing slash — one canonical URL per
   page, good for SEO + cache hits), request logging, security headers, and the assembled static web root
   (the app's bundled JS/CSS + everything under public/). In dev the CLI serves the webroot from disk and
   hot-swaps CSS on edit; in prod [Assets.lookup] is the embedded asset map baked in by `fennec release`. *)
let common =
  [ Paw.Normalize_path.make ();
    Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* a dev secret for the /contact form's Session (the post-redirect-get flash) + CSRF token. A real
   deployment reads this from the environment; the brochure hard-codes a demo value like the reference app. *)
let contact_secret = "sandpaw-contact-demo-secret-please-change"

(* the site: SSR pages (routed by file under web/apps/sandpaw/) wrapped in the Default document shell, with
   the component [%%style] inlined and the app bundle hydrating the page (for the Blend Builder). One extra
   route: the server-rendered /contact form handler. *)
let main =
  Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  (* the /contact form (server-rendered, no JS): Session backs its flash, Csrf backs the token the form
     embeds; [Paw.form] wires GET (render) + POST (validate → again/redirect) to the ppx-generated [serve].
     Mounted BEFORE the SSR catch-all so /contact answers here rather than falling to the app's 404. *)
  |> Paw.use (Paw.Session.make ~secret:contact_secret ())
  |> Paw.use (Paw.Csrf.make ~secret:contact_secret ())
  |> Paw.form "/contact" Sandpaw_handlers.Contact.serve
  |> Paw.app (Fur_ssr.handler ~styles:Sandpaw_styles.css ~mounts:[ Sandpaw_app.Routes.mount ])

let () = Fennec.serve [ main ]
