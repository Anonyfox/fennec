# fur

**The isomorphic component layer** — signals, JSX (`.mlx`), SSR + hydration, and the reactive
head/data/router trio, in pure OCaml. One component source renders to HTML on the server (Eio) and
hydrates in the browser (js_of_ocaml); the reconciler is written against an abstract backend, so the
engine is unit-tested with no DOM at all.

## A component

```text
let make ?(label = "count") () =
  let count = signal 0 in
  <span className="counter">
    <button onClick={count -= 1}>−</button>
    <span>{label}: {!count}</span>
    <button onClick={count += 1}>+</button>
  </span>
```

That is a complete `.mlx` component: `let`-bindings are setup (run once), the trailing JSX is the
render thunk (re-runs reactively), and the ppx wires the component shape. Signals: `signal v` create ·
`get s` / `!s` read (subscribes) · `set s v` · `update s f` · `s += n` / `s -= n`. Writes are
synchronous (a `get` after `set` sees the new value); re-renders flush in a microtask batch (`batch`,
`flush_sync`, `memo`, `watch`, `on_mount` complete the set). `onClick={expr}` evaluates as a thunk.

## The `.mlx` dialect (JSX with OCaml inside)

Bare text, `{expr}` interpolation, and standard JSX rules. `fur mlx` reads it in a build and `ocamlmerlin-fur` in an editor. The
three desugars beyond stock mlx:

1. **auto-`node`/`frag`** — a `{expr}` child becomes a vnode automatically; a `vnode list` child
   (an `{each …}`) gets an implicit fragment. Idempotent: already-a-vnode passes through.
2. **`!s`** — sugar for `get s`, gated to `.mlx` files only.
3. **bare text is text** — `{expr}` is the *sole* value escape (a literal `(` is prose). The only
   surprises are HTML/JSX's own: whitespace collapses, and a literal `{` needs quoting.

Errors report **column-exact** positions in the original `.mlx` (`Positions` knows where each part of the text
for the parser comes from).

## What renders where

- **SSR** (`fur.server`): `Fur.to_html` walks the vnode tree to a string; a two-pass driver
  seeds `Data` resources so the first paint carries real data. `Fur.raw` injects verbatim markup —
  **server-only**: the client renders it inert (hydration adopts the SSR output as-is; a fresh
  client render shows the source as text — there is deliberately no markup-injection op in the
  browser backend).
- **Hydration** (`fur.client`): adopts the SSR DOM node-by-node with tag validation — a
  drifted node is rebuilt, never silently patched wrong.
- **Reconciliation** (in `fennec.fur`, the core): keyed diffs move only displaced nodes (LIS
  minimal-move); component re-renders patch in place and track root-shape swaps.
- **Head / Data / Router**: data-driven reactive `<head>` (deepest-wins merge), SSR-seeded typed
  resources (`Data.model` with a `Json.t` of yours; `Data.local` with its fetcher in the component, which the
  browser's bundle never has and which is asked by the page's own address, behind the page's guards),
  and a base-aware isomorphic router.

A `Data` resource is `Loading` until its JSON arrives, then `Ready`; readers serve the `fallback`
until then. A failed fetch keeps the fallback (degrade, never crash) — surfacing fetch errors is a
deliberate future extension of the `set_source` contract.

## Package map

| Lib | Role |
|---|---|
| `fur` | the engine: signals, elements, head, data, router, the reconciler, `to_html` |
| `fur.server` | rendering for a web server, the dispatch to the apps, e-mails |
| `fur.client` | what a page boots in the browser |
| `fur.platform`, `.native`, `.browser` | the one split between both, a virtual library |
| `fur.spec`, `fur.html` | HTML's elements and attributes, and functions for them in an `.ml` |
| `fur.ppx`, `fur.ppx.rules` | what makes a component of a file, and the same for a ppx that does more |
| `fur.mlx` | the syntax of a `.mlx`: `Surface` for the markup, and the parser of mlx |
| `fur.tools` | routes, styles, islands and the browser's copies, of the files of an app |
| `fur` (command) | `fur.mlx` and `fur.tools` for the rules of a build |

## Design points

- **React-class by choice**: component-coarse reactivity over a vdom. Solid/Svelte fine-grained is a
  known ceiling, not chased — the bundle floor and the reconciler stay small.
- **Zero platform branching**: the engine is pure; native/browser differences live behind the
  virtual `Platform` module, resolved at link time.
- **The bundle pays only for what it uses**: unused Form/Data/Sift are DCE'd from app bundles
  (verified: an app using none of them ships none of them); inline tests are stripped from client
  mirrors by the ppx flag.
