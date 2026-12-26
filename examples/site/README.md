# site: everything Fennec has, in one example

Two apps on two hosts. The same `.mlx` is drawn on the server and lives in the browser. No React, no npm, no JavaScript by hand.

```
examples/site/
  server.ml               the two endpoints: what stands before the pages, which app is shown
  collections/            what is stored: task, ticket, ticket_event
  lib/                    types and rules that both sides use: hello_form, todo_form, site_info
  workflows/              what the app does: tickets, maintenance, the welcome mail
  web/
    theme.css             the colours of everything
    apps/main/            the site; a file is an address
      layout.mlx            stands around each page
      index.mlx, about.mlx  /, /about
      products/id_.mlx      /products/:id
      guide/rest__.mlx      all below /guide/
      guide/layout.mlx      stands around these, within the other layout, and stays from one to the next
      login.mlx             where guests are sent
      hello.mlx             a form that the server draws: view and submit
      greet.mlx, me.mlx     pages with a load, each with a script of its own
      api/health.ml, …      addresses for machines
      not_found.mlx         for what is not there, with a 404
      style.css, script.ts  the frame of the app, and foreign JavaScript
    apps/admin/           the office, on admin.localhost
    components/           parts of pages, each with its style and its tests in the same file
    emails/               a mail, written like a page, and the layout of all mails
    methods/              what components ask of the server
  public/                 files, served as they are
  test/                   core/, http/, browser/, system/: what needs a database, a server, a browser, `fennec dev`
```

`dune` and `dune-project` are three short stanzas; `.fennec/app.dune` is Fennec's own and the same in every app. A new file in any of these folders
works as soon as it is there. In `components/`, `lib/`, `collections/`, `workflows/` you may use subfolders as you like: a file's name is its module,
wherever it lies.

## How it fits together

- **An app never carries another one's code.** What is in `apps/admin/` is in no script of `main` (the browser suite looks). A page with a `load` has
  a script of its own, which is fetched only by who opens it.
- **What is the server's stays there.** The browser's copy of a file is made without the bodies of `load`, `submit`, actions and methods, and without
  whatever only these use. `examples/test/bundles` reads the finished scripts and looks for a key.
- **Styles stand in the component**, in `[%%style]`, and reach only its own elements. They win over the frame (`style.css`), and that over the theme.
  `admin` recolours the shared components by one line, `--brand`.
- **Data of a component**: `Data.local` and `Data.model_local` name the code that fetches it, beside the markup. It is there on the first paint.

## What is shown where

| where | what |
|---|---|
| `counter.mlx` | state of one component, `+=` and `-=` |
| `forms/todos.ml`, `todo_list.mlx`, `stats.mlx` | state that several components share |
| `forms/name_form.mlx`, `apps/main/hello.mlx` | one form and its rules, in the browser and drawn by the server |
| `greeting.mlx`, `marketing/site_card.mlx` | data fetched on the server, a text and a type |
| `browser_box.mlx`, `visits.mlx`, `browser_kit.mlx` | what only a browser has: `on_mount`, localStorage, sizes, the clipboard |
| `task_list.mlx`, `methods/add_task.mlx` | live data, and a change that is seen at once and confirmed by the server |
| `user_badge.mlx`, `apps/main/me.mlx` | who is signed in: filled in once the page lives, or drawn for that person |
| `products/index.mlx` | typed links: `Paths.Main.products_id ~id:"7"` |

## Routing (file-tree, all real modules)
| file | route | notes |
|---|---|---|
| `index.mlx` | `/` | |
| `about.mlx` | `/about` | literal segment = filename |
| `products/index.mlx` | `/products` | folders nest |
| `products/id_.mlx` | `/products/:id` | trailing `_` = **dynamic param** `id` |
| `guide/rest__.mlx` | `/guide/*` | trailing `__` = all below that no other page takes |
| `not_found.mlx` | none | what is shown for an address that no page has, with a 404 |

Param names must be valid OCaml module names, so the marker is a **trailing underscore**
(`id_` → `:id`) rather than `[id]`. Inside the page the param is **auto-bound and typed**:
`id_.mlx` gets a `let id : string` injected from the filename — just use `id`. For outgoing
links there are functions, checked by the compiler: `Paths.Main.products_id ~id:"7"`.

## Run it

```sh
cd examples/site
fennec dev             # main on http://localhost:4001, admin on :4002, both by host on :4000
fennec test            # the tests that stand in the code, and test/core
fennec test http       # against a running server; browser and system likewise, or all
fennec release         # dist/server: one program with everything in it
```

`fennec test system` starts the real `fennec dev` and edits this example: ports and processes that are left behind, an error and its repair, a page
that is current after an edit and after undoing it. `--manual` adds the one that empties the build folder.
