# Sandpaw Coffee — the brochure / one-pager archetype

A desert roastery's marketing site: a handful of server-rendered pages, one playful client island,
one contact form. **The simplest thing people ship, and the most common** — this app is the floor of
the fleet: it proves fennec is pleasant when you need almost nothing, and its folder layout teaches
"you only pay for what you use" by what it *doesn't* contain.

## The category

The presence/marketing family is the largest slice of the web by count: landing pages, business and
brochure sites, portfolios and resumes, nonprofit/cause sites, event and wedding pages, restaurant
and local-storefront sites ([HubSpot's 28 types](https://blog.hubspot.com/website/types-of-websites),
[Forbes — types of websites](https://www.forbes.com/advisor/business/software/types-of-websites/)).
The defining traits:

- **Read-mostly, SEO-critical.** Content changes rarely; discovery is organic search + social
  shares, so meta/OG tags, structured data, sitemaps, and fast first paint are the whole game.
- **One conversion action.** A landing page "eliminates distractions and guides visitors toward
  completing one specific action" ([nonprofit landing-page guide](https://www.trajectorywebdesign.com/blog/nonprofit-landing-page-best-practices)) —
  here: the contact/order-inquiry form.
- **Optional client-side delight.** Static at heart, but a small interactive moment (a configurator,
  a gallery, a map) is common — an *island*, not an app.

Every static-site generator and template gallery leads with this family
([Vercel — marketing site templates](https://vercel.com/templates)); a fullstack framework must make
it feel *lighter* than reaching for a generator, not heavier.

## The app

**Sandpaw Coffee** roasts beans in the dunes. Pages:

- `/` — the one-pager: hero, story, three signature roasts, visit-us block (hours + map image), and
  the contact form.
- `/roasts` — the small catalog page (static content, no commerce — that's `shop/`'s job).
- The island: **the Blend Builder** — pick body/acidity/roast on three sliders, get a playful
  recommendation ("Dune Dust — for the bold") computed client-side. Pure whimsy, zero backend.
- The form: name + email + message → validation → an email to the roastery via the outbox, plus a
  friendly SSR "thanks" state. No database collection needed — the email IS the record.

## How it works (the fennec shape)

Axes: **static** app — SSR-only pages (+1 hydrated island) · **no database** · **no accounts** · forms only ·
async = one outbox email.

- One endpoint (`Paw.endpoint`) with the standard middleware trio (`Normalize_path`, `Logger`,
  `Security_headers`) and `Fennec.static` for assets.
- A **static** app (`let static = true` in `web/apps/sandpaw/main.mlx`): pages are `.mlx` components
  rendered to plain HTML, no app bundle exists (none is built), and the document shell has no `#app`
  root — just `{Doc.outlet ctx}{Doc.scripts ctx}` (static, so the script slot stays empty but for an island). The Blend Builder is the one component with
  client-side signals; it declares itself an island (`let island = Island.plain __FILE__ make`) and `/`
  embeds it like an element, `<Blend_builder.island />`. So `/` loads ONLY the islands bundle, which
  hydrates just that marker, and every other page — `/roasts`, `/contact`, the 404 — ships zero JS.
- The contact form is a **handler** (`web/handlers/contact.mlx`: its `type t` model + view + typed
  `submit`, mounted with one `Paw.form "/contact"` line behind Session + Csrf scoped to `/contact`) —
  the server-rendered form story, no SPA machinery; it renders in the same Default document.
- `Mail.send` for the notification; in dev it lands in the captured dev mailbox (`MAIL_URL` unset →
  logged/captured), so the loop is testable with zero SMTP setup.

Layout (note the absences — no `store/`, no `workflows/`, no admin app):

```
examples/brochure/
  server.ml            # endpoint + serve, ~30 lines
  web/
    apps/sandpaw/      # file-routed pages (index/roasts/not_found) + layout + main config + css manifest
    components/        # hero, roast_grid, blend_builder, site_nav, site_footer, visit_block (.mlx)
    documents/         # default.mlx — the one shell, for the pages and the form alike
    handlers/          # contact.mlx — the form's Sift model (type t), view and submit, in one file
  public/              # favicon.svg, robots.txt, sitemap.xml
  test/
    http/              # pages 200, form happy/sad paths, headers
    browser/           # the island hydrates; slider → recommendation text
```

## Implementation hints

- **SEO pass is the point.** Per-page `<title>`/description via Fur's `Head`; OG + twitter cards;
  JSON-LD `LocalBusiness` (hand-written `Fur.raw` block — server-only, exactly what `raw` is for);
  `sitemap.xml` + `robots.txt` as two tiny routes; canonical URLs.
- **Favicons via the CLI**: generate the whole set from one source PNG with `fennec image` — the
  example should *use* the toolchain it ships with.
- **Form hygiene**: Sift codec validation (name/email/message lengths + email shape), CSRF via the
  session paw, and a post/redirect/get "thanks" state so refresh never re-submits. (A public production
  form would add a honeypot + a per-IP `Rate_limit` on POST; kept out of the minimal archetype.)
- **Cache posture**: static assets far-future (prod) via the built-in content-aware caching; pages
  ETag'd for cheap 304s. Only `/` loads JS (the islands bundle, for its one island); no other page does.
- **The 404**: a branded not-found page via `Status_pages` / `~on_error` — small, but it's the first
  thing a reviewer clicks.
- **Testing**: `let%http` — every page 200 + key strings, a real 404, form validation errors render
  inline, CSRF rejects a token-less POST, a valid POST redirects + flashes, security headers present.
  `/` carries the island marker + the islands bundle and no app bundle; `/roasts` contains no `<script>`.
  `let%browser` — the Blend Builder hydrates and reacts. No system cut needed.
- **Done when**: `fennec dev` boots it with zero config, `fennec test all` is green, images are sized,
  and the whole server.ml fits on one screen.
- Before wiring anything unfamiliar: `fennec discover "send an email from a form"`,
  `fennec discover "set per-page meta tags"`.

## Sources

[HubSpot — 28 types of websites](https://blog.hubspot.com/website/types-of-websites) ·
[Forbes — types of websites and their features](https://www.forbes.com/advisor/business/software/types-of-websites/) ·
[Trajectory — nonprofit landing page best practices](https://www.trajectorywebdesign.com/blog/nonprofit-landing-page-best-practices) ·
[Orizon — landing pages that convert (2025)](https://www.orizon.co/blog/our-10-favourite-landing-page-designs-in-fall-2025-and-why-they-convert) ·
[Vercel — templates gallery](https://vercel.com/templates)
