# Fennec Supply Co. — the e-commerce archetype

A desert-expedition gear store: catalog, cart, checkout and orders, with a back room to run it. There is
no payment provider: an order is placed as *awaiting payment* at a documented seam. The spec is
[CONCEPT.md](CONCEPT.md); this file maps how it is built.

```sh
# from the repo root: the dev server on the embedded Burrow DB (web → :9164, back room → :9165)
fennec dev --port 9163 --target @examples/shop/dev _build/default/examples/shop/server.bc

# from this folder
fennec test http           # catalog + filters, pack math, checkout happy/sad, accounts, the back room
fennec test browser        # the whole purchase in Chromium, scripts off
dune build @runtest        # (repo root) money edges + THE oversell race, on burrow
```

In dev the back room seeds a shopkeeper, `shopkeeper` / `open-sesame` (dev only). A production shop
creates one with `echo "$PW" | ./server accounts create alice --role admin`.

## Where each idea lives

| concern | file |
| --- | --- |
| the data: products, orders (integer cents, no floats anywhere) | `collections/product.ml`, `order.ml`, `money.ml` |
| the pack (cart): session-backed, works signed out | `workflows/pack.ml` (encode/decode, pricing against the live catalog) and what changes it, the actions of `web/components/add_to_pack.mlx` and `web/apps/supply/cart.mlx` |
| **placing an order**: re-read stock, refuse short lines, decrement, create, mail | `workflows/placement.ml` — one `[@workflow]`, confirmation mail `[@after]` it |
| the order state machine + its mails | `workflows/transitions.ml` — `next` is the whole machine; cancelling restocks |
| the payment seam | `workflows/payments.ml` — the integration guide is the comment |
| restock, the Monday low-stock digest | `workflows/shelf.ml` (`[@cron "0 7 * * 1"]`) |
| the storefront (static, zero JS) | `web/apps/supply/` — `gear/slug_.mlx` (JSON-LD, OG, canonical), `category/cat_.mlx`, `search.mlx`, `cart/`, `orders/id_.mlx`, `account.mlx` |
| checkout, signup, the product editor | `web/apps/supply/checkout.mlx`, `signup.mlx`, `web/apps/backroom/products/slug_.mlx` — each form with what it does, in one file |
| the back room (static, behind the `admin` role) | `web/apps/backroom/`, closed by its `layout.mlx` |
| the catalog seed + product art | `seed/catalog.ml`, `seed/art/*.svg` → `fennec image` makes the 400/800 webp set at build time (`seed/art/dune`) |

## Choices worth knowing

- **Static pages read the request directly.** Both apps are `static = true`: they ship no bundle, so
  their pages run only on the server and read the session, the signed-in user and the database straight
  away (`Accounts.me ()` is who is asking, `Paw.Conn.current ()` the request). Components stay prop-pure, so any of them can become
  an island later.
- **The oversell race is a test, not a hope.** `test/core/test_oversell.ml` lets eight buyers check out
  the last stove at once, each on its own domain: one order, stock 0, seven "sold out". The
  workflow's transaction makes the re-read and the decrement one step.
- **Every form works without JavaScript.** Add to pack, quantities, checkout and every back-room action
  are plain POSTs that answer 303, each carrying the framework's CSRF field.
- **The pack belongs to the browser, not the account.** Signing in or up leaves it untouched, so there
  is nothing to merge. An order placed while signed in is stamped with the buyer and listed on
  `/account`; a guest's order lives at its unguessable link.
- **Links in mails point at the right endpoint.** `Paw.Url.absolute ~endpoint:"admin" "/stock"` is the
  real dev port under `fennec dev`, and `FENNEC_URL` / `FENNEC_URL_ADMIN` in production.
- **Avoid page names that match a library module.** With `include_subdirs qualified`, a route file
  becomes a module, so `cart.mlx` would shadow a `Cart` workflow module. That is why the workflows are
  `pack.ml`, `placement.ml` and `shelf.ml`.
