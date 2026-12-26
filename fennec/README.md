# fennec — the runtime

The HTTP server, middleware, isomorphic UI, and the Pulse reactive data layer. One package, several libs; the
precise API lives inline in each module's `.mli`. `Fennec` (the `app` lib) is the facade you call.
(The standalone [`hunt`](https://github.com/fennec-ml/hunt) and [`burrow`](https://github.com/fennec-ml/burrow) packages
live at the repo root, not under here.)

## HTTP core — `fennec.core`

Request/response, `Http.meth`, MIME, HTTP-date, RFC semantics (ETag / Range / conditional), cookies,
multipart, and a WebSocket channel. RFC-correct, colocated unit tests.

## Paw — the middleware primitive — `fennec.paw`

A **paw** is `Conn.t -> Conn.t`: it *declines* (passes through) or *answers* (short-circuits the
rest). Routes, static serving, the websocket upgrade, and the SSR app are all paws. Compose with
`Paw.seq`; order is precedence. **The default is nothing** — add capability as needs grow:

| when you want… | paw |
|---|---|
| request logs · trace id · metrics | `Logger` · `Request_id` · `Metrics` |
| security headers · CORS · rate-limit | `Security_headers` · `Cors` · `Rate_limit` |
| sessions · CSRF · basic-auth | `Session` · `Csrf` · `Basic_auth` |
| HTTP→HTTPS behind a proxy | `Force_https` |

Write your own in a line: `let mine : Paw.t = fun c -> Conn.before_send c (…)`.

`Accounts` is the native identity layer: signed-cookie browser sessions, `user_id`, `auth_context`,
and `session_doc`/`session_paw` on HTTP/SSR, Pulse/DDP method rebinding, publication `user_id`,
password login, custom strategies, and shared email/OIDC/SAML/passkey/OAuth/SCIM identity helpers
that converge on one `login_with_identity` resolver for linking and JIT signup. Account management
covers lifecycle status, username/profile/email mutation, password policy, password
change/reset/enrollment, email verification, passwordless email links/OTP, passkey JSON ceremonies,
OIDC JWKS/ID-token verification, SAML, SCIM endpoint provisioning, identity link/unlink/merge, MFA
enrollment/step-up/backup codes, typed MFA-aware login completions, org membership/invites, route
guards, and opt-in route helpers without baking in mail delivery or templates. Core flows append
account/security audit events, and the identity/RBAC/audit pieces are designed to produce common
enterprise due-diligence and compliance evidence without forcing that complexity on small apps.
`fennec.accounts.client` gives Fur/Pulse apps Meteor-like client
ergonomics (`current_user`, `current_user_id`, `current_logging_in`, `login_with_password`, token
resume, signup/logout, password lifecycle, email verification, MFA completion) with typed `Logged_in` / `Mfa_required` /
`{code; reason}` results instead of raw BSON guessing. Named provider presets cover the common social
case through discoverable `OAuth.Providers.all` / `Oidc.Providers.all` catalogs plus named helpers
for GitHub, Google, Microsoft Entra ID, Apple, Facebook, Discord, Slack, GitLab, LinkedIn, Okta,
Auth0, Keycloak, and other common partners.
Opt-in app-wide RBAC is native: typed `Accounts.Roles.Role.t` / `Permission.t` values, canonical
`users.roles` storage, external string validation for SSO/SCIM mappings, and server-side
`require_role` / `require_permission` guards that deny by default.
Persistence is one Mongo-shaped `Accounts.Store.t`. The native framework path consumes the global
Mongo state: real `MONGO_URL` for production, explicit `MONGO_URL=:memory:` for test instances, and
a clear missing-Mongo error state otherwise. The store is built from `MONGO_URL` alone — ONE
backend-blind store over minimongo / embedded Burrow / native mongod, with users, identity links,
challenges, passkeys, organizations, MFA enrollments, SCIM state, audit, and index setup under one
handle (`Store.minimongo ()` stays the fast reference backend for tests). Design notes:
[`docs/internal/ACCOUNTS.md`](../docs/internal/ACCOUNTS.md).

## Accounts — `fennec.accounts`

The framework-native identity layer, hardwired into `Fennec.serve`: password / email-verification, MFA,
passkeys (WebAuthn), OAuth, OIDC, SAML, SCIM, orgs + RBAC, an audit log, and rate limiting — the
"multiplayer" substrate nearly every app needs, solved once in the framework instead of hand-rolled and
strung together in userland. Persistence rides burrow; the HTTP/DDP surface is built
on Paw. Design notes: [`docs/internal/ACCOUNTS.md`](../docs/internal/ACCOUNTS.md).

(The Eio server (HTTP/1.1, HTTP/2, WebSocket), static serving, Host routing and in-process TLS live in the
package [`paw`](https://github.com/fennec-ml/paw); `Fennec.serve [endpoints]` remains the single entry point.)

## HTTPS — in-process, opt in incrementally

No nginx, no reverse proxy; pure-OCaml TLS (`tls` / `x509` / `mirage-crypto`), no Lwt.

| `Fennec.serve …` | you get |
|---|---|
| `[eps]` | plain HTTP — `:80` in prod; `$PORT` / `FENNEC_PORT` behind a proxy or PaaS |
| `~tls:(Tls.of_files ~cert ~key)` | your own certificate — `:443`, and `:80` sends everybody on to it |
| `~acme:(Acme.auto ())` | certificates of Let's Encrypt for all `~hosts` of the endpoints, ordered and renewed while the server runs |
| `~acme:(Acme.auto ~dns_provider …)` | + **wildcards** (`*.tenant.app`), proven through your DNS |
| `~acme:(Acme.auto ~on_demand …)` | + the domains of customers, each **when somebody comes for it** |

The server begins at once, and a name is served as soon as its certificate has come; the log says when,
or why not and when the next try is. Each name is looked after by itself, so one that does not lead here
yet keeps no other waiting. In development nothing is ever ordered. Certificates are kept in
`$FENNEC_ACME_DIR` (else `~/.local/state/fennec/acme`): in a container that has to be a volume. A store
of your own (`Paw.Cert_store`) shares them among several servers, of which one orders. Self-contained
binaries link `libgmp` statically across the mac / linux (incl. musl) matrix.

## Fur — the isomorphic UI — `fennec.fur`

Components written in OCaml that server-render to HTML and hydrate in the browser, from one source.
Signals (`signal` / `get` / `set`), a vdom + reconciler, a typed file-tree router, a `<Head>` manager,
and data resources with fast-render seeds. No React / Melange / preact runtime — the client is a
js_of_ocaml bundle.

## Pulse — reactive data, end to end — `fennec.pulse` (+ `.mongo` · `.server` · `.live`, over `fennec.ddp`)

**Pulse** is the live heartbeat of your data — the data-side counterpart to Fur. Meteor-style sync:
DDP publications/subscriptions over WebSocket, a Mongo/minimongo query + observe engine with
change-stream-backed **live queries**, and **SSR-with-live-data** (the server renders live data into
the first paint, the browser hydrates flicker-free, then the subscription streams deltas). Every
change is a **Beat**; Pulse keeps every client in **Rhythm**. The backend is selected from the
global Mongo state: real `MONGO_URL` for production, explicit `MONGO_URL=:memory:` for tests, and
`fennec dev` auto-starts/adopts a local MongoDB when `mongod` is available.

Aggregation runs in-memory too, with cross-collection **`$lookup` / `$unionWith`** — the same joins on
the server and (over its subscribed subset) on the client. The client **reconnects and resyncs** after
a dropped socket; methods report success/failure via `Pulse.call_result`; a publication that takes params is one typed,
shared declaration (`Pulse.Publication.define`, `Pulse.publish_with` / `Pulse.subscribe_with`). At scale, every subscription to the same query rides **one shared
backend observe** (refcounted), so a broadcast feed costs one selector eval per change, not one per
viewer. And the whole vertical is **multicore-safe** — the server runs one Eio domain per core, and
the data layer holds one structural discipline throughout (locks guard snapshots/commits; events
deliver outside all locks, in commit order), proven by multi-domain stress tests.

**Writes go through methods — the one blessed path** (no allow/deny, by decree). A method is one
typed value shared by server and client (`Method.define name ~args ~result` — the codec IS the
validation; drift is a compile error), with **opt-in optimistic UI** (`?stub`): the stub's writes win
instantly via the client cache's precedence band, the server's `updated` (behind a write fence)
reveals truth, and seeded id streams make the optimistic row and the real row one row. Methods are
serial per connection and re-send on reconnect (at-least-once). **Offline mode is built in**: a
dropped (or silently dead — heartbeat-detected) connection keeps the app fully working from the
cache with optimistic writes buffering in order, and one reconnect handshake heals the cache and
flushes the buffer; `status`/`pending_writes` signals drive the affordances. The guide:
[`../docs/internal/METHODS.md`](../docs/internal/METHODS.md).

**Coming from Meteor, your daily words don't change — only the namespace.** `Pulse.publish` /
`subscribe` / `method` / `call`, `find`, `insert` / `update` / `remove`, and `Ddp` / `Mongo` /
`Minimongo` all stay literal: Pulse rides on those honest, Meteor-compatible substrates, so the
brand lives in the namespace, not the verbs you type.

---

The precise API + every parameter is inline in the `.mli`s. Architecture / decision records:
[`../docs/internal/`](../docs/internal/) (`DATAFLOW`, `CLI-INTEROP`, …).
