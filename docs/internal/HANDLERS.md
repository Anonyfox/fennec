# HANDLERS — standalone full HTTP handlers (one .mlx, own bundle)

**What a handler is (settled).** A *handler* is ONE file — `web/handlers/<name>.mlx` — that is a
full HTTP handler: a server `load : conn -> outcome` fused with an isomorphic `view : payload -> vnode`,
over a `payload` type (`type t [@@deriving model]`). `load` is a **full HTTP action** — the SAME
`view`/`payload` can be served as a hydrated SPA (`render p` — seed + SSR + own bundle), as plain
static no-JS HTML (`html p` — same view, no bundle and no seed), content-negotiated to `json codec v`,
or as `text`/`redirect`/`not_found`/`error`. You **mount it yourself** in `server.ml` at any path —
`Endpoint.get "/greet" Site_handlers.Greet.serve` — with path params, **reusable** across
paths/endpoints. Central-router DX; no auto route table.

```ocaml
(* web/handlers/greet.mlx — the whole handler. No key/bundle/boot/dune. *)
type t = { who : string; count : int } [@@deriving model]
let load conn =                                  (* server-only; stripped from the bundle *)
  match Conn.param conn "name" with Some n -> render { who = n; count = String.length n }
  | None -> render { who = "world"; count = 5 }
let view (p : t) = <main><h1>(node ("Hello, " ^ p.who))</h1><Counter start=(p.count) /><Task_list /></main>
```

**Two kinds, dispatched by shape.** A file with a `load` (above) is an **SPA handler** — hydrated, its
own jsoo bundle, content-negotiated. A file with a `submit` instead is a **form handler** — server-
rendered HTML, NO bundle, the redirect-vs-rerender form flow (below). The fur ppx routes on `load` vs
`submit`; both author the view in `.mlx` JSX, both live in `web/handlers/`, both mount manually.

## The model: cross-stage persistence (unchanged, still the science)

A handler is a TWO-STAGE computation: stage 1 = `load`; stage 2 = `view`/hydration. Only the
CROSS-STAGE-PERSISTENT values cross (multi-stage programming — MetaOCaml; Eliom's injections +
converters): the serializable values the view consumes. The CONVERTER is the **`Codec`**; behaviour
(Fur signals) + live data (Pulse subscriptions) cross as HANDLES, never serialized. We are **not
LiveView** (no server-held state) — autonomous Meteor-style clients. **Leak-proof by construction:**
only `codec.enc payload` crosses; the Conn/secrets/Pulse-handles have no codec; **`Server_only`** makes
a secret un-encodable, so a leak is a compile error. (See `fennec/fur/handler/handler.mli`.)

## How the ppx fuses one file (Eliom's section split, one flag)

A handlers library declares the chrome every handler renders in ONCE, on its ppx line:
`(pps fennec.fur.ppx -- -handler -handler-template Default.make -handler-styles App_styles.css)` — the
app's document shell and scoped styles, so a handler needs no `let template` / `let styles` (one that
declares its own still wins: a back-office form in another shell). The form's model lives in the handler
itself — `type t = { … } [@@deriving model]` — unless another file shares it.

The name of the file is that of its payload in the page (`handler:<name>`) and of its bundle (`/_handlers/<name>/main.js`). With
`-handler`, the ppx makes:
- **server** (`-handler`): `load` with the facade opened locally (so `Conn`/`render`/`redirect`/
  `Server_only` resolve) and `serve`, which is one call of `Fennec.Fur.Handler.serve` (of `Fennec.Fur.Form.serve` for a form);
- **client** (`-handler -browser`): no `load`, and `boot` (`Fur_csr.start_page` over the
  seeded `view`), so the jsoo bundle never sees `Conn`.

The two compilations are the server lib `site_handlers` and a `(subdir client …)` mirror (`copy_files`
+ `-browser`) — one folder, no parallel `pages_client` tree.

## The dune mechanism — N isolated bundles, zero hand-dune (the hard-won part)

Per-handler isolated bundles need a per-handler `(executable (modes js))`, and **dune cannot generate a
stanza it evaluates in the same pass** (every `dynamic_include` of a rule-generated `.inc` *in the same
dir* is a dependency cycle — verified four ways). The escape (from the official *Using Rule Generation*
howto) is **two sibling subdirs where the generator depends only on the EXTERNAL source dir**:

- `client/handlers/gen/` runs `route-gen handler-bundles <web/handlers> . site_handlers_client`,
  globbing `web/handlers/*.mlx` (never `../run`), emitting `dune.inc` with, **per handler, a boot
  rule + a private jsoo `(executable)`**;
- `client/handlers/run/` is just `(dynamic_include ../gen/dune.inc)` + one fixed staging rule that
  copies the generated `*.bc.js` into a served tree `served/_handlers/<name>/main.js`.

The webroot `--public`s that tree (so `fennec build`'s `--public` became repeatable). **jsoo separate
compilation** (the dev-profile default) compiles each module to JS once and links per-executable, so the
N bundles share artifacts and stay incremental — touch one handler, only its bundle relinks.

Net userland footprint to add a handler: **drop a `.mlx` in `web/handlers/` + one
`Endpoint.get` line.** No per-handler dune, no boots, no webroot edits, no external CLI step.

**Apps use the same mechanism.** `route-gen app-bundles` emits, per `web/apps/<app>/`, its boot
rule + private jsoo `(executable)` + CSS rule into `client/apps/gen/dune.inc`; `client/apps/run`
consumes it and stages `served/_apps/<app>/{main.js,main.css}`. `client/dune` is gone. The webroot is
just three `--public`s (public + apps + handlers). Adding an app OR a handler is drop-a-folder with
**zero dune edits anywhere**; the only operational dirs are the generated `client/apps` and
`client/handlers` gen+run pairs.

## Full HTTP handler — the outcome set

`load : conn -> 'p outcome`, with smart-verb constructors (in scope inside `load`):
`render p` (hydrated SPA) · `html p` (same view, plain static HTML) ·
`json codec v` (JSON body, same codec) · `text s` · `redirect url` · `not_found` · `error n`. The
example `greet.mlx` content-negotiates one payload three ways — `/greet` (SPA), `?format=json`
(JSON, no seed/bundle), `?format=html` (static HTML, no seed/bundle) — verified by the http
suite. So a handler is genuinely a full HTTP citizen, not just a page.

## Form handlers (server-rendered, no bundle)

A **form handler** is the same one-file idea for the classic POST/redirect/re-render form — the middle
layer between an inline paw and a full SPA. It has NO client bundle (server-rendered HTML, zero JS):

```ocaml
(* web/handlers/hello.mlx *)
type t = { name : string [@trim] [@non_empty] [@max_len 40] } [@@deriving model]
let view (f : Form.ctx) =                         (* the form — flash, per-field errors, kept input *)
  <main className="page">(Form.flash f)
    <form method_="post" action="">(Form.csrf f)
      <input type_="text" name="name" value=(Form.value f "name") />(Form.error f "name")
      <button type_="submit">"Greet"</button>
    </form></main>
let submit _conn (t : t) =                         (* on VALID input -> a form outcome *)
  if reserved t.name then again [ "name", "that name is reserved" ]   (* re-render, input preserved *)
  else redirect "/hello" ~flash:("Hello, " ^ t.name)                  (* post-redirect-get *)
```

- **`view : Form.ctx -> vnode`** — the `ctx` (built by the ppx, a plain value — concurrency-safe, unlike
  the still-racy `Head`) carries the conn, the flash, and the validation errors. Helpers: `Form.flash`,
  `Form.csrf` (= `Handler.csrf_field`), `Form.value ?initial f name` (an edit form's stored value first; after a refused
  POST exactly what was submitted — a cleared field stays cleared), `Form.checked ?initial f name` (the
  same for a checkbox), `Form.error f name` (the per-field codec message).
- **`submit : conn -> t -> Form.outcome`** — runs on codec-VALID input and returns an outcome, so
  **re-rendering HTML is first-class** (not a fixed branch): `again [field,msg]` (re-show the form with
  errors, input preserved), `redirect url ~flash` (PRG), `page vnode` (an arbitrary result page).
  Codec-invalid input (`[@non_empty]` …) auto-`again`s *before* `submit`, with the field errors + the
  submitted values. (`fennec/web/form.ml` — `ctx`/`flash`/`csrf`/`value`/`error`/`outcome`.)
- **ppx (`-handler`, by shape):** `submit`+no-`load` → generate `get` (render the form), `post`
  (`Form.read` → `submit` or auto-rerender), `serve` (dispatch on `Conn.meth`). `-browser` strips it
  to `type t` (no client). **route-gen skips the bundle** for any handler without a top-level `let load`.
- **Mount** one line: `|> Endpoint.form "/hello" Site_handlers.Hello.serve` (registers GET+POST to the
  one `serve`). Pair with `Paw.Session` + `Paw.Csrf` for flash + token.

## More than one button: `let%action`

A page has one `submit`, and often more buttons: remove a member, change a role, send an invite again. Each is a `let%action` in the
same file, so the button, what it does and what is refused stand together, and `server.ml` has no address for it.

```ocaml
let%action set_role ~user () (role : Mate.role) =
  let mate = Team.set_role (Accounts.signed_in ()) (Here.pack_id ()) user role in
  stay ~flash:(mate.handle ^ " is now " ^ Mate.role_label role) ()

let view … = <form method="post" action=(set_role ~user:m.user)>{Fur.csrf_field ()}<select name="role">…</select><button>"Save"</button></form>
```

- In the view the action is its link, `?do=set_role&user=u1`. It has no path, so it is the page's own address: the parts of that address
  and the guards in front of it hold for the action, and a file that is mounted twice works at both places.
- An argument with a label stands in the link (a string, or with its type: `~(page : int)`). Behind the `()` come the fields of the form by their
  names, or the whole form by its model, `(t : Invite.t)`. `~conn` is the connection.
- It answers as a `submit` does, `redirect url` or `page vnode`, and with `stay ()`: back to the page, with the query it had.
- `Fennec.invalid`, `Fennec.forbidden` and a field that is not valid are the alert of the page (`Fur.alert ()`), a `Fennec.not_found` is a 404, and
  so is a link that no page has written. A GET of the link shows the page and does nothing.
- It works in both kinds of file, with a `load` and with a `submit`. The browser's copy has the link and nothing of the body. A page with
  actions is mounted with `Paw.form`, since it takes a POST.
- A component gets its links from the page, as functions, so it knows no address (`examples/saas/web/components/member_table.mlx`).

The parts: `fennec/fur/ppx/action_file.ml` (what the file becomes), `fennec/fur/handler/action.ml` (the link), `Form.acting` in
`fennec/web/form.ml` (the POST).

## Considered + rejected: auto-`default` from `[@@deriving model]`

The earlier "bank it" item — derive a zero-value `default` so a seed read could fall back — was
examined and **dropped**, for reasons worth recording:

- **It was solving a non-problem.** A handler `view` is `payload -> vnode`; the boot reads the seed as
  a *plain value* (`Handler.payload`), and the seed is ALWAYS present on a rendered handler (the server
  seeds before shipping the bundle). There was a vestigial signal-form `resource ~fallback` (from the
  old page model) that nothing used — it has been **removed**. With no fallback site, no default is
  needed. `Handler.payload` *raising* on a missing seed is correct: it's a "can't happen / corrupt page"
  signal, and a silent default would mask the bug.
- **A derived default is semantically wrong as often as right.** The zero value of a record
  (`{ who=""; count=0 }`) frequently **violates the model's own validation** (`who` is `[@non_empty]`),
  so "default value" and "valid value" are different concepts the deriver can't reconcile. And
  sum/abstract types have no canonical zero at all.
- **Where an empty value IS wanted — forms, new minimongo docs — it's a caller concern**, supplied
  explicitly (and validated), not silently synthesized by the model deriver.

Net: handlers stay fallback-free and the model deriver stays honest (a model is its *codec* +
`Fields`, nothing pretends to be a valid blank). Nothing structural remains banked.
