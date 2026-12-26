# `fennec.accounts`

Meteor-style accounts, hard-wired into Fennec: passwords, signed-cookie sessions, email
verification / magic-links / OTP, MFA (TOTP + backup codes), passkeys (WebAuthn), OAuth, OIDC,
SAML, SCIM provisioning, organizations, and code-declared RBAC — all over one Mongo-shaped store
(`minimongo` / embedded `burrow://` / `mongod`, behind one backend-blind handle).

Accounts is not a pluggable adapter; it is the framework's identity substrate. `Fennec.serve`
prepends the identity paw to every endpoint and registers the built-in DDP methods automatically,
so a handler just reads the request user:

```ocaml
let handler conn =
  match Fennec.Accounts.user_id conn with
  | Some uid -> Paw.Conn.text conn ("hello " ^ uid)
  | None     -> Paw.Conn.redirect conn "/login"
```

The substrate is always present but inert until you turn features on: with no `MONGO_URL` and no
config, every request resolves to `Accounts.user_id conn = None`, database-backed operations fail
with a clear `Store_error`, and the full route/method set is still there (just unused). Turning a
feature on never weakens the default posture — the enumeration guard, the login throttle, and the
verified-email gate always apply.

The full public interface is `accounts.mli` (every value below is declared there); the per-module
deep-dives live under [`docs/`](docs/README.md).

---

## Who is there, from the first paint on

A page is drawn on the server for whoever asked for it. `Fennec_accounts_client.current_user ()` in a component is that person there already, and
each publication gives what this person may see, by the same rule as over the socket: `~where:(fun ~user_id -> …)` gets the same id. So a page that
belongs to somebody is complete before any JavaScript runs, and the browser takes it over as it stands.

```ocaml
module Accounts = Fennec_accounts_client

let make () =
  let user = Accounts.current_user () in
  <span class="user-badge">
    {match !user with
     | None -> <a href="/login">Sign in</a>
     | Some u -> <b>{"Hello, " ^ Option.value u.username ~default:"there"}</b>}
  </span>
```

That is so for a sign-in with a form, which leaves a cookie. One over the socket (`login_with_password` in a component, as in Meteor) keeps its token in
the browser: the server draws the page for a guest then, and the person is there once the socket is. `examples/chat` does that.

**Nobody gets a page of somebody else.** Each drawing has data of its own, which ends with it, and the answer to somebody who is signed in says
`Cache-Control: private`, so no cache in between keeps it. What is drawn for a guest is the same for all guests, and may be cached.
(`fennec/pulse/app/test/test_ssr_viewer.ml` draws the pages of two people into each other.)

**What a component does not show is not thereby hidden.** What somebody may read is decided by the publication and the method, what they may open by
`let access = …` in the layout, the page or the address. The live signals and the verbs (`login_with_password`, `logout`, …) are in
`Fennec_accounts_client`; on the server it is `Accounts.me ()`, or `Accounts.user_id conn`.

### A page with a `load`

Where a page needs more than its publications give, [`load`](../fur/handler/handler.mli) has the request. It gets who `access` has let in and hands on what
this person may see. It is the server's alone and not in the page's script; only what it gives to `render`, a value with a codec, goes to the browser.

```ocaml
(* web/apps/main/me.mlx *)
let access = signed_in

type t = { username : string; roles : string list } [@@deriving model]

let load ~conn _me =
  match Accounts.current_user (Accounts.current ()) conn with
  | Ok (Some u) -> render { username = Option.value u.username ~default:"(no username)"; roles = Accounts.Roles.role_names u.roles }
  | Ok None | Error _ -> redirect "/login"

let view (me : t) = <h1>{"Signed in as " ^ me.username}</h1>
```

`let access = signed_in` sends everybody else to the login before anything of the page is made. The whole file is
[`examples/site/web/apps/main/me.mlx`](../../examples/site/web/apps/main/me.mlx).

---

## The DX: one declarative config object

A whole app is configured from a single value. Start at `Accounts.defaults` and override one field
at a time; declare it once with `Accounts.declare` in a `workflows/` module (that library links whole,
so the server and `fennec console` both boot with it — Meteor's `Accounts.config`). `defaults` reproduces today's behaviour exactly —
every optional feature off, secure password defaults, framework session/route defaults, no
providers — so the config only ever turns features *on*.

The umbrella record (`accounts.mli`, `type config`):

```ocaml
type config = {
  session   : session_config;
  password  : password_config;
  mail      : Mailer.templates option;         (* Some ⇒ the password/email routes are wired *)
  passkeys  : passkeys_config option;      (* Some ⇒ the passkey routes are wired *)
  orgs      : orgs_config option;          (* orgs.scim_prefix = Some p ⇒ the SCIM battery at p *)
  rbac      : Roles.policy option;         (* the app's role→permission map; None ⇒ empty policy *)
  routes    : routes_config;               (* { auth_prefix; me_path } *)
  providers : external_identity provider list;   (* SSO; each mounts authorize + callback routes *)
}
```

### Step 0 — zero config

Accounts is on, anonymous identity is `None`, password login + sessions work, the DDP methods are
registered. Nothing to write — just don't declare anything.

```ocaml
let () = Fennec.serve [ web ]
```

### Step 1 — require a verified email before any session

```ocaml
(* workflows/access.ml *)
let () =
  Accounts.declare
    { Accounts.defaults with
      password = { Accounts.defaults.password with require_verified_email = true } }
```

To actually send the verification / reset / enrollment emails, set `mail` — this also mounts the
password/email HTTP routes under `routes.auth_prefix`:

```ocaml
let accounts =
  { Accounts.defaults with
    mail = Some (Accounts.Mailer.default ~from:"Acme <no-reply@acme.test>" ()) }
```

These are Fennec's own mails. One of the app's own, `web/emails/please_verify.mlx`, takes the place of any of them:
`{ (Accounts.Mailer.default ~from ()) with verify_email = (fun to_ ~url -> Please_verify.mail_to to_ ~url) }`.

### Step 2 — add one OAuth provider (a one-liner)

A provider preset bundles the authorize/token/userinfo endpoints plus the default token-exchange
HTTP, so a provider is a single call. The presets return a `result` (endpoint config can be
malformed — a bad `redirect_uri`, an empty `client_id`), so unwrap it into the list. Prefer a *loud*
unwrap over a bare `Result.get_ok`: at boot a misconfig should fail with **why**, not a context-free
`Invalid_argument "Option.get"`. Each protocol module renders its own error, so pass the matching
`string_of_error` to a small helper:

```ocaml
(* fail loudly at startup with the actual reason; the renderer is per-protocol *)
let or_die to_s = function Ok v -> v | Error e -> failwith (to_s e)

let github =
  Accounts.OAuth.github
    ~redirect_uri:"https://app.acme.test/auth/github/callback"
    ~client_id:"…" ~client_secret:"…" ()
  |> or_die Accounts.OAuth.string_of_error

let accounts = { Accounts.defaults with providers = [ github ] }
```

The auto-wiring mounts `GET <auth_prefix>/github` (authorize) and
`GET <auth_prefix>/github/callback` for you.

### Step 3 — OIDC SSO, optionally mapping claims to app roles

`?role_map` turns the verified principal into app-wide role strings, applied after the login
succeeds (it is inert when omitted):

```ocaml
let google =
  Accounts.Oidc.google
    ~redirect_uri:"https://app.acme.test/auth/main/callback"
    ~client_id:"…" ~client_secret:"…"
    ~role_map:(fun principal ->
        match principal.email with
        | Some e when Filename.check_suffix e "@acme.test" -> [ "admin" ]
        | _ -> [])
    ()
  |> or_die Accounts.Oidc.string_of_error   (* same helper as Step 2, OIDC renderer *)

let accounts = { Accounts.defaults with providers = [ google ] }
```

Other OIDC presets: `Oidc.microsoft ~tenant_id`, `Oidc.okta ~domain`, `Oidc.auth0 ~domain`,
`Oidc.keycloak ~base_url ~realm`. SAML: `Saml.okta ~issuer ~sso_url ~entity_id ~acs_url
~trusted_keys` (the IdP POSTs a signed assertion to the ACS route — no token-exchange HTTP).
Escape hatches keep the exchange app-owned: `OAuth.custom ~exchange`, `Oidc.from_connection`,
`Saml.from_connection`.

### Step 4 — passkeys (WebAuthn)

Setting `passkeys` mounts the registration/assertion JSON routes:

```ocaml
let rp =
  Accounts.Passkey.relying_party ~id:"app.acme.test" ~name:"Acme" ()
  |> or_die Accounts.Passkey.string_of_error

let accounts = { Accounts.defaults with passkeys = Some { relying_party = rp } }
```

### Step 5 — orgs + RBAC

`rbac` declares the one role→permission policy the whole app evaluates against (route guards, `can`,
org-scoped checks — all read it). `orgs.scim_prefix` mounts the SCIM 2.0 provisioning battery:

```ocaml
let policy =
  Accounts.Roles.policy
    [ Accounts.Roles.role Accounts.Roles.Role.admin
        [ Accounts.Roles.Permission.v_exn "billing.write" ] ]

let accounts =
  { Accounts.defaults with
    rbac = Some policy;
    orgs = Some { scim_prefix = Some "/scim/v2" } }
```

Pages say it with `let access = may Access.write` (see [below](#who-may-open-what-let-access)). A route that is mounted by hand is guarded by hand:

```ocaml
let admin =
  Paw.Endpoint.make ~name:"admin" ()
  |> Paw.Endpoint.pipe_matched
       [ Accounts.require_user ();
         Accounts.require_permission (Accounts.Roles.Permission.v_exn "billing.write") () ]
```

### The whole thing, stacked

Each step is additive — the final config is just every override on one record:

```ocaml
let accounts =
  { Accounts.defaults with
    password  = { Accounts.defaults.password with require_verified_email = true };
    mail      = Some (Accounts.Mailer.default ~from:"Acme <no-reply@acme.test>" ());
    passkeys  = Some { relying_party = rp };
    orgs      = Some { scim_prefix = Some "/scim/v2" };
    rbac      = Some policy;
    routes    = { auth_prefix = "/auth"; me_path = Some "/me" };
    providers = [ github; google ] }

let () = Accounts.declare accounts
```

At boot `Fennec.serve` (and the console) hands the declared config to `Accounts.start`, which applies it to the process-native instance
(`Accounts.current ()`) and folds it through `Accounts.Wiring` into a route table + a method gate.
Outside a Fennec app (a bare test) call `Accounts.start ~config ()` directly.

### Who may open what: `let access`

The page to sign in is a page of the app, with its form and what happens with it in one file. Signing out stands behind a button:

```ocaml
(* web/apps/desk/login.mlx *)
type t = { login : string; password : string } [@@deriving model]

let access = opened public

let view () (f : Form.ctx) =
  <form method="post">
    {Form.error f ""}
    <input name="login" value=(Form.value f "login") autocomplete="username" />
    <input name="password" type="password" autocomplete="current-password" />
    <button>Sign in</button>
  </form>

let submit () (t : t) = redirect (Accounts.sign_in ~login:t.login ~password:t.password ())

(* web/components/topbar.mlx *)
let%action sign_out () =
  Accounts.sign_out ();
  redirect "/login"
```

`Accounts.sign_in` leads on to where the visitor was headed. A miss shows the form again and never says what was wrong with it, and tries are
limited for each address and each account.

Who may open something is said where it is. A layout says it for all of its app, and a page or an address adds what it needs itself:

```ocaml
let access = signed_in                         (* web/apps/desk/layout.mlx *)
let access = may Access.publish                (* web/apps/desk/new.mlx *)
let access ~id = Access.own_order ~id          (* web/apps/desk/orders/id_.mlx: a function of yours, which proves it *)
let access = opened public                     (* web/apps/desk/login.mlx: the layout is not asked *)
```

All are asked, from the layout inwards, before anything of the page runs. A guest who is refused is sent to `/login?next=<where they were going>`,
the page at `/login` of that app or of another one of the endpoint. Somebody
who is signed in gets a **403** with the reason, never a way back to the sign-in, and `Fennec.not_found ()` is a 404 for everybody.

An app does not compile until its layout says who may open it, and an address for machines says it itself, whatever stands around it. `public` is an
answer. In a live app, whose pages follow each other in the browser, a page with an `access` of its own is always loaded, so a click asks the server
too. What is not there is asked for like a page, so a closed app does not tell what it has. The socket of an endpoint is for its live apps, and opens
for whoever one of their layouts lets in.

Who is asking is one question everywhere on the server — a page or handler render, a method, a
publication: `Accounts.me ()` (Meteor's `Meteor.userId()`; `None` when anonymous). A plain route
handler passes its conn, `Accounts.me ~conn:c ()`: the request is ambient only where something
renders, so routes pay nothing for it. Where
somebody must be there, `Accounts.signed_in ()` is the id itself. `Accounts.allowed ?scope permission` and
`Accounts.in_role role` answer for the caller; `Accounts.permits ?scope uid permission` for anyone —
plain booleans, where a missing user or a store error denies.

Development builds never throttle sign-ins from this machine (loopback): every tab, test suite and
console shares that address. Production throttles loopback like anyone.

### Configuration ordering

The umbrella `config` is applied to the process-native singleton on the **first** access — the
declaration is read by `Accounts.start` at boot, which must run **before** the first `Accounts.current ()`. The
singleton's session fields (`cookie` / `path` / `lifetime` / `validate_every_request`) and its `policy`
are construction-time: they are frozen when the instance is first built, so a later `start` cannot
change them on an already-materialised singleton. Hooks (below) and the mutable password policy
(`Accounts.configure`) can be set afterwards; the session shape and RBAC policy cannot. In practice:
configure once, at startup, before any route handler or hook registration runs.

---

## Hooks

Meteor-style extensibility points, registered on the process-native instance (`Accounts.current ()`)
in startup. They are observe/veto callbacks, not config fields, so register them after `start` /
the boot (see ordering, above).

```ocaml
let accounts = Accounts.current ()

(* Veto or observe a credential login AFTER the credentials verify, BEFORE a session is issued.
   Returning Error rejects the login (password / passwordless paths). *)
let () =
  Accounts.validate_login_attempt accounts (fun (attempt : Accounts.login_attempt) ->
      match attempt.user with
      | Some u when List.exists (fun (e : Accounts.email) -> e.address = "banned@acme.test") u.emails ->
        Error "account disabled"
      | _ -> Ok ())

(* Observe a successful login (metrics, last-seen, welcome side effects). *)
let () = Accounts.on_login accounts (fun (u : Accounts.user) -> Printf.printf "login: %s\n" u.id)

(* Observe a FAILED login — unknown account / wrong password / inactive / a validate veto.
   The attempt carries allowed = false and a reason tag; the reactable twin of the audit log. *)
let () =
  Accounts.on_login_failure accounts (fun (attempt : Accounts.login_attempt) ->
      Printf.printf "login failure (%s): %s\n" attempt.strategy
        (Option.value attempt.reason ~default:"?"))

(* Veto an EXTERNAL (OAuth / OIDC / SAML / identity) login just before it mints a session —
   Meteor's beforeExternalLogin. Any hook returning false aborts. This is the SSO-deny gate:
   a provider `role_map` only ENRICHES roles after login, it cannot reject; deny here instead. *)
let () =
  Accounts.before_external_login accounts (fun ~strategy:_ ~identity ~user:_ ->
      match identity.email with
      | Some e -> Filename.check_suffix e "@acme.test"   (* only this domain may SSO in *)
      | None -> false)
```

Other hooks: `Accounts.on_create_user` (reject/alter a new user before insertion, `user -> (user,
string) result`), `Accounts.on_logout` (`user_id option -> unit`), and `Accounts.register_strategy`
(register/replace a custom login strategy).

---

## Environment variables

| Variable | Purpose | Default / prod requirement |
| --- | --- | --- |
| `FENNEC_SECRET` | The stable secret that signs session cookies/tokens (HMAC). | Optional in dev: unset ⇒ a fresh **ephemeral** per-process secret is minted, so every restart invalidates all sessions and multiple instances cannot share one. **Required in prod** (≥ 16 bytes) for durable, horizontally-shared sessions. Set-but-shorter-than-16-bytes is a hard startup error. |
| `FENNEC_URL` | Base URL for the email action links (`verify-email` / `reset-password` / `enroll-account` / login-code). | Defaults to `http://localhost`. Set it to your public origin in prod, or pass a per-call `~link` to the `send_*_email` verbs. |
| `MONGO_URL` | Selects the data backend the Accounts store rides (shared with the rest of the framework). | Unset ⇒ the store is **unavailable** (anonymous identity is `None`; DB-backed ops fail with a clear `Store_error`). `:memory:` ⇒ minimongo (tests); `burrow://<path>` ⇒ the embedded engine; a `mongodb://…` URL ⇒ `mongod`. |

---

## Architecture

The library is layered bottom-up; each layer opens only the ones below it. Two leaf sub-libraries
(`fennec.accounts.primitives`, `fennec.accounts.features`) hold the pure, HTTP-free,
storage-free logic; the engine, store, HTTP, and facade sit in `fennec.accounts` itself.

### `fennec.accounts.primitives` — the pure leaves (no cross-module deps)

| Module | Responsibility |
| --- | --- |
| `Accounts_identity` | external-identity keys (oauth/oidc/saml/passkey/scim subjects) + the link store |
| `Accounts_challenge` | single-use HMAC-verified, TTL'd, replay-safe tokens / codes / state / nonces |
| `Accounts_password` | PBKDF2-HMAC-SHA256 hashing + policy, constant-time verify |
| `Accounts_rate_limit` | the token-bucket brute-force throttle |
| `Accounts_roles` | typed `Role` / `Permission` + the `policy` (role → permission map) |
| `Accounts_audit` | the redacting append-only audit log |

### `fennec.accounts.features` — per-protocol auth, on top of the primitives (no HTTP, no store)

| Module | Responsibility |
| --- | --- |
| `Accounts_email` | email ownership, verification, magic-link, OTP |
| `Accounts_mfa` | TOTP + backup codes + step-up factors + assurance |
| `Accounts_org` | organizations, memberships, invites, domains, tenant auth policy |
| `Accounts_oauth` | OAuth2 + PKCE |
| `Accounts_oidc` | OpenID Connect (RS256 ID-token verification, over `oauth`) |
| `Accounts_passkey` | WebAuthn registration / assertion |
| `Accounts_saml` | SAML 2.0 request/response + XML signature |
| `Accounts_scim` | SCIM 2.0 provisioning (over `identity` + `org`) |

### The engine — `accounts_base.ml` (a thin glue: `include`s the modules below, in dep order)

| Module | Responsibility |
| --- | --- |
| `Accounts_types` | the data model (`user`, `email`, `token`, `auth_context`, the `provider` variant), aliases, helpers |
| `Accounts_secrets` | CSPRNG/hashing/constant-eq, the signed-session codec + revocation gate, the MFA-secret seal (touch with care) |
| `Accounts_user` | what a user may look like: names and addresses in one form, none of them twice |
| `Accounts_identity_bridge` | `external_identity` + per-provider identity glue + service factories |
| `Accounts_runtime` | `make` / `configure` / hooks / audit + the strategy→audit/mechanism maps (breaks the lifecycle↔login cycle) |
| `Accounts_request` | the cookie-verifying paw + the `require_*` guards + `can` / `can_in` |
| `Accounts_lifecycle` | user / password / email / role / MFA-enrollment / org / identity-link writes |
| `Accounts_login` | session issue + the `login_with_*` family + step-up + the session store verbs |
| `Accounts_http` | the `*_paw` route constructors + SCIM provisioning |

### Store, HTTP, methods, config, facade

| Module | Responsibility |
| --- | --- |
| `Accounts_codec` | the record↔BSON codecs (the plumbing under `Store`) |
| `Accounts_collection_store` | the backend-blind collection-store builder |
| `Accounts_store` | where accounts are kept: in memory, or in the collections of the database that the address names |
| `Accounts_native` | the accounts of this process (`current` / `boot` / `start`), and `Wiring` (config → route table + method gate) |
| `Accounts_methods` | the Meteor-shaped DDP `Methods` functor (`createUser` / `login` / `logout` / …) |
| `Accounts_session` | the HTTP session-view serializers (`session_doc` / `session_paw`) for SSR/`/me` |
| `Accounts_provider_presets` | the one-liner provider constructors (`OAuth.github`, `Oidc.google`, `Saml.okta`, …) |
| `Accounts_http_client` | the ambient fail-closed outbound-HTTPS transport the presets call (installed by `Fennec.serve`) |
| `Accounts_profile` | the optional Sift-typed view of `user.profile` (`profile_codec` / `typed_profile` / `set_typed_profile`) |
| `Accounts_mailer` | the transactional email templates (rendered with Fur, delivered through `fennec.mail`) |
| `accounts.ml` | the public facade: a 38-line glue that re-exports the engine + satellites to satisfy `accounts.mli` |

### The two public faces

The top-level `Accounts.*` namespace carries the ~40 daily-drivers: `user_id`, `create_user`,
`login_with_password`, `logout`, `require_user` / `require_role` / `require_permission`,
`verify_token`, `list_sessions` / `revoke_session`, the `send_*_email` verbs, and the config
(`defaults` / `start` / `Wiring`). Everything a 95%-of-apps newcomer never touches —
the `*_paw` route constructors (for custom URL layouts; the config mounts the defaults), the
MFA-aware `*_completion` login branches, the protocol identity resolvers + `external_identity`
builders, identity-link administration, the passkey ceremony primitives, the low-level codecs, and
the deprecated explicit-instance guard shims — is grouped under **`Accounts.Advanced`**. Nothing was
removed from the library; `Advanced` is a discoverability grouping in `accounts.mli`.

---

## Security model

Match the code, not the marketing — these are the actual guarantees (`accounts_secrets.ml`,
`primitives/accounts_password.ml`, `primitives/accounts_rate_limit.ml`).

- **Password hashing.** PBKDF2-HMAC-SHA256, **600 000 iterations** by default (the OWASP-2023
  floor), random per-user salt, stored as `pbkdf2-sha256$<iters>$<salt>$<derived>`. Verification is
  **constant-time** (`constant_eq` accumulates a difference over the full length). A hash with another
  number of iterations is replaced when its account signs in, so you can raise it at any time. The same
  brings hashes along from elsewhere: a hasher whose `verify` knows them, too (see `Accounts.Password.hasher`).

- **Sessions.** The browser session is a **signed cookie** carrying only non-secret identity
  metadata (HMAC-SHA256 over the encoded session). The token store keeps only **hashed** tokens,
  each with the non-secret `session_id` of its session. A session gets a new token whenever a page
  resumes it and keeps its id, so `revoke_session` ends it with all of its tokens; it is the source of
  truth for **per-session revocation**. What has expired is cleared away with the next sign-in.
  `verify_token` (and resume) consult that row each time, and a request with a cookie once in half a minute
  for each session. So `revoke_session` / `logout` / `logout_other_clients` take effect at once on the
  server that does it and within half a minute on the others; `validate_every_request` (off by default)
  asks on *every* request. A changed password or a way to sign in that is taken out ends every session but
  the one named by `current_sid`. Recording a session
  is **fail-closed**: if the row cannot be persisted, the login fails atomically.
  The **live connection** of a page asks for its session when it opens and every half a minute, whatever
  the cookie says. So it ends at most that long after the session does (signed out here or elsewhere, a new
  password, a closed account, expired), and the page connects again as nobody. For whatever else of yours
  stays open longer than a request there is `Accounts.session_lives`.

- **MFA-secret seal.** TOTP secrets are written through `seal_mfa_secret` — an authenticated
  HMAC-keystream seal (versioned `v1`, MAC verified constant-time) keyed by the instance secret.
  Unsealing is **fail-closed**: any value that is not a valid `v1` seal reads as absent, never as
  plaintext, so a tampered or unsealed stored value can't defeat the seal.

- **Enumeration resistance.** A password login that fails says the same, and does the same work,
  whether the password is wrong, there is no such account, or it has no password because its owner
  comes through Google, say (`password.ambiguous_error_messages`, on by default; the hooks and the
  audit log still see the real reason). Only an account that has not signed in since you raised the
  iterations answers faster than the others. `issue_password_reset` / `send_reset_password_email` return
  success even for addresses with no account, so the UX cannot be used as an account oracle. Nor can
  the time that it takes: the mail is left to the outbox, and nobody has an answer before 50 ms.
  *Deliberate trade-off:* signup is **not** non-enumerating — `create_user` / the `createUser` method
  return a distinct `Duplicate_email` / `Duplicate_username` so the form can say "that's taken"
  (Meteor parity; a usable-signup-UX vs strict-enumeration-resistance call). Front a public signup with
  the throttle (already on) and, if you need it, a CAPTCHA.

- **Somebody else's address.** Whoever proves an address, by a provider that has checked it, a mailed
  code or a link for a password, does not share an account with somebody who has only typed it in. An
  account that never had a verified address goes to them without the password, the providers, the passkeys
  and the sessions of before, and the audit log says so; with a second factor it stays closed
  ([the rules](docs/identity/README.md#whose-account-it-is)).

- **Brute-force throttle.** A token-bucket limiter (`Accounts_rate_limit.make`) guards the `login`
  and `createUser` DDP methods — **5 attempts / 10 s** by default (Meteor's `DDPRateLimiter`),
  keyed on **both** the client IP and the login selector, so neither a single IP nor a single
  account can be hammered. A throttled attempt spends nothing; retune or disable via the limiter.
  Codes of a second factor are counted for the account: after five wrong ones in a row there is one try
  every three minutes, and each sign-in is over after five wrong ones of its own.

- **SSO transport.** The provider presets' default token-exchange runs over the framework's
  prod-safe outbound HTTPS client (tls-eio + x509 + ca-certs, peer **verified against the OS trust
  store, never downgraded**), captured once at boot. OIDC presets verify the **RS256 ID-token
  signature + iss/aud/exp/nonce** before trusting a principal; OAuth/OIDC carry PKCE + state, and the
  answer is only taken from the browser that has asked, for the account that has asked, so a sign-in
  has to begin under the host name of its `redirect_uri`; SAML verifies the XML signature against pinned `trusted_keys`. Email is trusted as verified only when
  the provider attests it (`email_verified`). `before_external_login` is the per-login veto for
  domain/org allow-lists. *Note:* a provider `role_map` is post-login **enrichment** — it maps the
  verified principal to app roles *after* the session is minted, so it can never **deny** a login (and
  a failure to apply it is non-fatal, surfaced to the audit log as a `Role_change` / `Failure` event).
  To gate who may SSO in at all, return `false` from `before_external_login`.

The crypto in `Accounts_secrets` and `Accounts_password` was carried **verbatim** through the
refactor — the enumeration / replay / seal guarantees did not move.

---

## Testing

Every test stands right behind the function that it tests, and runs against a store in memory. What several of them share is
`accounts_fixtures.ml`, of which nothing is in a release. What needs a database on disk lives under [`test/`](test/):

- `test/accounts_backends_test.ml` — drives the **public** Accounts API over the embedded
  `burrow://` engine (a temp dir, no `mongod`) and asserts backend parity: password login + token +
  username login, case-insensitive unique email/username, sparse username indexes, per-session
  revocation, and RBAC-guard equivalence. Runs under `dune runtest`; fails the build if accounts
  ever breaks on burrow.

Run the suite:

```sh
dune runtest fennec/accounts
```

which covers the engine integration suite (1221 tests) plus `fennec/accounts/features` (950),
`fennec/accounts/primitives` (78), and the burrow parity exe. `dune build @check` and
`dune build @all` cover the whole workspace.
