# PWA — installable, offline-booting apps (as-built)

Status: **as-built (living record).** Framework-owned end to end. One declaration, `Fennec.endpoint ~pwa:(Fennec.Pwa.v name ~icons …)`,
is the user's consent to offline persistence. Guide order: METHODS.md (methods/offline semantics) → this file (what survives reloads).

## Tier 1 — installability + offline shell (`fennec.pwa`)

`Pwa.v` is all that an app says. The endpoint serves `<scope>manifest.webmanifest` and `<scope>sw.js` (with
`Service-Worker-Allowed`) and puts the registration into the head of each page. What the worker keeps is computed: the scripts and
stylesheets of the endpoint's apps (`Web_app.files`, from the generated routes) and the icons, of these only what is there. The cache
VERSION is a digest of their contents, so a release with one changed file is a new cache and the older ones are deleted. Kept files are
cache-first in production and network-first while the app is developed; **navigations network-first with offline fallback to the
last seen copy of the page** — whose embedded SSR seed restores its data through the normal seed → tentative → quiesce path. Updates are user-confirmed: the new worker WAITS;
`Pwa_client.update_available ()` (a Fur signal) flips; `Pwa_client.apply_update ()` swaps + reloads.
Multiple PWAs per origin = one scope per app subpath; multitenant-by-host = separate origins.

## Tier 2 — persistent data cache (`Ddp_client.connect ~persist:"<ns>"`)

Each subscription's data snapshots to local storage (debounced on deltas + immediately at every
`ready`) via `Merge_store.snapshot_sub` — the SEED format, carrying only the sub's OWN fields. On
the next boot, `subscribe` restores the snapshot as a seed: warm data instantly, fully offline,
TENTATIVE until the next live `ready` re-confirms (quiescence prunes what died while away). Storage
is namespaced (`fennec:<ns>:…`) — subpath apps on one origin never collide. **Identity hook:** call
`Ddp_client.purge_storage` on logout/user-switch; one user's cache must never leak to the next.
Backend: localStorage, synchronous BY DESIGN (restores happen at exact boot points — no async races
to reason about); the ~5MB quota fits "what you were subscribed to + the outbox"; IndexedDB is the
named seam if an app outgrows it (the interface would go async — a deliberate later decision).

## Tier 3 — persistent write outbox

Buffered methods survive reloads as `(name, params, seed)` (`Outbox` codec — closures don't
survive, so results are fire-and-forget post-reload, Meteor's semantics). On boot the outbox
re-issues each entry with a FRESH id and its ORIGINAL seed, and `Method.stub_replay` re-runs its
stub — the deterministic seed streams remint byte-identical optimistic ids, so the rows reappear
exactly as they were, before the socket even opens. The normal flush + `updated` reveal then
resolves them with the proven server-wins reconciliation. At-least-once across sessions: write
idempotency stays the app's concern, now with a longer fuse. The outbox key is **TAB-scoped** (a
sessionStorage-persisted suffix): two tabs sharing one persist namespace never clobber or
double-execute each other's pending writes — sessionStorage is per-tab and survives that tab's
reloads, exactly the right lifetime. Data snapshots ARE shared across tabs (any tab's snapshot is
valid data; last-writer-wins is benign), and a stopped subscription deletes its snapshot.

## Delta resync (v2 — the 100MB-class enabler, as-built)

A resubscription against a fennec server downloads only the DIFFERENCE. Mechanism: `Sub` carries
`have` — per collection, (id → `Doc_hash` of fields, a canonical-order MD5/12hex fingerprint both
sides compute identically). The session wraps the publication's sink (`Session.resync_wrap`, pure +
unit-tested): a replayed `added` whose fields hash to the client's copy is SKIPPED; held-but-changed
docs pass (client re-adds idempotently); at `ready`, every held doc the replay didn't cover gets an
explicit `removed` — replacing the client's tentative/quiesce pass for that resubscription.
Capability-gated adaptively: the client sends `have` only after seeing a v2 beacon (`fennecUser`),
so first connects and stock-Meteor servers get the classic full replay + quiescence. Publications
are untouched — the filter is one per-session sink wrapper. Cost model: a warm
reconnect uploads ~30 bytes/doc held and downloads only changed/new docs, instead of re-downloading
the subscription.

## Out (named seams)

Push notifications (VAPID infra), SW background sync while the page is closed (DDP-in-worker or an
HTTP method-batch bridge), IndexedDB storage, precache manifests emitted at build time by the CLI.
