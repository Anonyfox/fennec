# Trails — the API service archetype

A link shortener + click-stats service with **no web UI at all**: versioned JSON endpoints, API-key
auth, signed outbound webhooks, and an http test suite that doubles as the living spec. This is the
"straight backend service" shape — machine-facing fennec, where the consumer is `curl`, a script, or
another program.

## The category

API-first services are their own family, distinct from websites: internal microservices, public
data APIs, integration glue, webhook relays, cron/background services (template galleries carry
whole Backend and Cron categories — [Vercel](https://vercel.com/templates); the "dynamic web
application" taxonomies all include pure-API backends —
[Octahedroid](https://octahedroid.com/blog/web-applications-types-and-examples-know-2025)).
The defining traits:

- **The contract is the product.** Stable versioned paths (`/v1/…`), machine-readable errors with
  correct status codes, and idempotent semantics where retries happen. Humans read the docs;
  machines read the responses.
- **AuthN is a header, not a session.** API keys / bearer tokens, per-key rate limits, and a
  key-management story (issue, list, revoke).
- **Events flow out too**: webhooks with HMAC signatures, retries, and an idempotency key — the
  half of API design most toys skip and most real integrations live on.

## The app

**Trails** — foxes follow scents; users follow trails. The service:

- `POST /v1/trails` `{url, slug?}` → a short trail (`https://host/t/:slug`); custom or generated slug.
- `GET /t/:slug` → 301 to the target, recording the click (the ONE non-`/v1` route — the redirect
  itself, which is the product).
- `GET /v1/trails` / `GET /v1/trails/:slug` → the trails of the key that asks + per-trail stats (clicks, last-clicked,
  referrer tally).
- `DELETE /v1/trails/:slug` → gone (410 afterwards, not 404 — deliberate semantics to document).
- Webhooks: register a URL per key; a click past a threshold (or every N clicks) POSTs a signed
  event. `POST /v1/webhooks/test` fires a sample delivery.
- `GET /v1` → self-description: every endpoint, one line each, as JSON (the API documents itself).
- `GET /healthz` via the stock paw.

## How it works (the fennec shape)

Axes: **no rendering** (JSON only) · CRUD + counters · **API keys, no user accounts** · webhooks
out · async = webhook delivery via the outbox.

- One endpoint of an app without pages, so every error is JSON (an unknown address, a wrong method, a crash),
  a size for every body, and `[@limit]` at what writes, which counts by API key.
- **`let access = Caller.by_key`** in each file below `/v1`: it reads `Authorization: Bearer`, compares with the hashed
  keys in the `keys` collection, and hands the key to the function. `/t/:slug` and `/healthz` are the
  only addresses without one, and a file that says nothing does not compile. Keys are minted by a tiny CLI-ish route (`POST /v1/keys` guarded by
  a root token from the environment) — key management without a UI.
- Trails + clicks are two collections with Sift codecs; the click write is fire-and-forget fast
  (the redirect must not wait on stats — measure it).
- The click and the outbound webhooks ride the **effects outbox** as typed effects
  (`Pulse.Outbox.define "webhook" Delivery.codec (fun ~id d -> …)`, `Pulse.Outbox.send`): the
  redirect sends the click, the resident worker records it and owes a delivery per hook, and
  delivers with the intent id as the idempotency key and HMAC-signs the body (the same
  `Webhook.verify` counterpart consumers would use — point at it in the docs route).

The layout. There is no page, so the app in `web/apps/api/` has no `layout.mlx`, and nothing is made for a browser:

```
examples/api/
  server.ml              the endpoint: what stands before the addresses, and GET /v1
  collections/           trail, api_key, click, hook
  lib/                   stamp: the time as text
  services/              caller: who is calling, and what that opens; outside: the fields that are shown
  workflows/             trails, api_keys, webhooks: signed, and sent until they are taken
  web/apps/api/          a file is an address, its functions are the methods, their comments what /v1 says of them
    v1/keys/               index.ml (post, get), id_.ml (delete)
    v1/trails/             index.ml (post, get), slug_.ml (get, delete)
    v1/webhooks/           index.ml (post, get), id_.ml (delete), test.ml (post)
    t/slug_.ml             the redirect
  test/
    http/                each address, each mistake, who may what, the webhooks
    system/              the whole way once, on `fennec dev`
```

## Implementation hints

- **Error shape discipline**: one JSON error envelope (`{"error","status",…}`) everywhere —
  including framework errors (405 keeps `Allow`), malformed JSON bodies (400 with a parse hint),
  and auth failures (401 vs 403 distinguished). Write the http tests FIRST for the error matrix.
- **Status-code semantics worth demonstrating**: 201 + `Location` on create, 409 on slug collision,
  410 after delete, 301 (not 302) for the redirect, `Retry-After` on rate-limit 429s.
- **Key hygiene**: store only a hash; show the key once at mint; prefix keys (`trl_…`) so they're
  greppable in leaks; constant-time compare (the pattern accounts already uses).
- **Webhook correctness**: sign with HMAC-SHA256 over the raw body, send `X-Trails-Signature` +
  an id + timestamp; document replay-window verification; deliveries retry via the outbox for three
  days — state at-least-once + idempotency-key semantics honestly.
- **The redirect hot path**: one indexed point-read + an enqueued count — verify with a quick
  micro-measure that stats add no visible latency; it's this app's covenant moment.
- **Self-description**: `/v1` returns the route list with method, path, auth, and a one-liner —
  derived from the addresses themselves (the comment above each function, read back through `Paw.describe`), so it
  can't drift from what's mounted; explorable from `curl` alone (agents love this).
- **Rate limits**: per-key token bucket on writes; the unauthenticated redirect gets a generous
  per-IP limit; both covered by http tests asserting the 429 + headers.
- **Testing**: the http cut IS the deliverable — auth matrix (no key / bad key / revoked key),
  CRUD happy paths, every error shape, webhook signature verification (receive the delivery in the
  test's own listener). The system cut boots the binary and runs one full round-trip.
- Discover first: `fennec discover "return JSON errors for an API"`,
  `fennec discover "verify a webhook signature"`, `fennec discover "rate limit by key"`.

## Sources

[Vercel — templates gallery (Backend / Cron categories)](https://vercel.com/templates) ·
[Octahedroid — web application types 2025](https://octahedroid.com/blog/web-applications-types-and-examples-know-2025) ·
[AppVerticals — types of web applications](https://www.appverticals.com/blog/types-of-web-applications/)
