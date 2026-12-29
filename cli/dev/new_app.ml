(* A new app: the folders with a page and a component in them, and the few files that dune wants. It is what an app of any size looks like. *)

let gitignore = "_build/\n.fennec/*\n!.fennec/app.dune\n!.fennec/collections.txt\ndist/\n.env\n*.install\n"

let server_ml =
  {tmpl|(* Which hosts show which apps. An app is a folder in web/apps/, and all that is in there is shown. *)

let () = Fennec.serve [ Fennec.endpoint "main" [ Routes.main ] ]
|tmpl}

let dune =
  {tmpl|; The packages from opam that the app uses beside Fennec.

(library
 (name packages)
 (modules)
 (libraries))

(include .fennec/app.dune)
|tmpl}

let dune_project ~name =
  {tmpl|(lang dune 3.17)

(using directory-targets 0.1)

__STANZA__

(package
 (name __NAME__)
 (allow_empty)
 (depends
  (ocaml (>= 5.4))
  fennec
  ; the tests. A release has none of it
  hunt))
|tmpl}
  |> Scaffold.subst ~find:"__STANZA__" ~repl:Doctor.stanza
  |> Scaffold.subst ~find:"__NAME__" ~repl:(Scaffold.lib_name_of name)

let layout_mlx =
  {tmpl|(* What stands around every page, and who may open them. *)
let access = public

let view =
  <main class="page">
    {outlet ()}
  </main>
|tmpl}

let index_mlx =
  {tmpl|let () = Head.title "Welcome to Fennec"

let view =
  <>
    <Welcome name="world" />
    <Counter />
  </>
|tmpl}

let not_found_mlx =
  {tmpl|(* For every address that no page has. *)
let () = Head.title "Not found"

let view =
  <section class="notfound">
    <h1>Not found</h1>
    <p>There is no page at <code>{pathname ()}</code>.</p>
    <a href=(Paths.Main.root ())>Back to the start</a>
  </section>
|tmpl}

let style_css =
  {tmpl|/* The frame of this app. How a component looks stands in the component. */
.page {
  max-width: 48rem;
  margin: 0 auto;
  padding: 2.5rem 1.25rem;
}
.notfound {
  text-align: center;
}
|tmpl}

let theme_css =
  {tmpl|/* The colours and fonts of everything. It is below the frame of an app (style.css), and that below the components. */
:root {
  --brand: #c25b34;
  --ink: #2a1c14;
  --paper: #fbf6ec;

  --font-body: system-ui, -apple-system, "Segoe UI", Roboto, sans-serif;
  --font-display: Georgia, "Times New Roman", serif;
}

*,
*::before,
*::after {
  box-sizing: border-box;
}

body {
  margin: 0;
  font-family: var(--font-body);
  color: var(--ink);
  background: var(--paper);
  line-height: 1.6;
}
a {
  color: var(--brand);
}
|tmpl}

let welcome_mlx =
  {tmpl|(* A component: what it shows, how it looks and what is tested of it are one file. The style reaches only its own elements. *)
[%%style {scss|
.welcome { text-align: center; padding: 2rem 0 1rem; }
.welcome-title { font-family: var(--font-display); font-size: clamp(2rem, 6vw, 3.2rem); color: var(--brand); margin: 0; }
.welcome-sub { color: var(--ink); font-size: 1.15rem; margin-top: 0.5rem; }
|scss}]

let make ~name () =
  <section class="welcome">
    <h1 class="welcome-title">Hello, {name} 🦊</h1>
    <p class="welcome-sub">Change a word in web/components/welcome.mlx, and look here.</p>
  </section>

let%test "welcome greets by name" =
  Hunt_unit.contains (Fur.to_html_of (make ~name:"world")) "Hello, world"
|tmpl}

let counter_mlx =
  {tmpl|(* State in the browser: [!count] reads it, [count := …] changes it, and what shows it follows. *)
[%%style {scss|
.counter { display: flex; align-items: center; justify-content: center; gap: 1rem; padding: 1.5rem; }
.counter-btn { width: 2.4rem; height: 2.4rem; border-radius: 50%; border: 1px solid var(--brand); background: transparent; color: var(--brand); font-size: 1.3rem; line-height: 1; cursor: pointer; }
.counter-btn:hover { background: var(--brand); color: #fff; }
.counter-value { font-size: 1.4rem; font-variant-numeric: tabular-nums; min-width: 3rem; text-align: center; }
|scss}]

let make () =
  let count = signal 0 in
  <section class="counter">
    <button class="counter-btn" onClick={count := !count - 1}>−</button>
    <span class="counter-value">{string_of_int !count}</span>
    <button class="counter-btn" onClick={count := !count + 1}>+</button>
  </section>
|tmpl}

let favicon_svg =
  {tmpl|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64" role="img" aria-label="Fennec">
  <rect width="64" height="64" rx="14" fill="#c25b34"/>
  <path d="M20 44 L32 18 L44 44 Z" fill="#fbf6ec"/>
</svg>
|tmpl}

let robots_txt = "User-agent: *\nAllow: /\n"

let readme ~name =
  Scaffold.subst ~find:"__NAME__" ~repl:name
    {tmpl|# __NAME__

```sh
fennec dev      # the server, and every edit in the browser at once
fennec test     # the tests in the code; http, browser and system ask a running server
fennec release  # dist/server: one file with everything in it
```

## Where things go

A file is one thing. Its folder says what kind, its name says which. A file that is there works; nothing is registered, except that `server.ml`
names the apps.

| | |
| --- | --- |
| `collections/` | what is stored: a file per collection, with its type, its rules and its indexes |
| `lib/` | functions and types that need nothing else: money, dates, a file format |
| `workflows/` | what the app does, on the server: every change of several things, schedules, reactions |
| `services/` | what the server is able to do and knows nothing of your app: a payment provider, a PDF |
| `web/apps/<app>/` | all that has an address, at the path of its address |
| `web/components/` | parts of pages, each with its style and its tests |
| `web/publications/` | what components show live: which rows, and who may see them |
| `web/methods/` | what components do on the server |
| `web/emails/` | mails, written like pages: `subject` and `view`; `layout.mlx` says who they are from |
| `web/theme.css` | the colours and fonts of everything |
| `public/` | files, served as they are |
| `private/` | files that only the server reads: articles, prompts, price lists. `Fennec.Private.file "prompts/support.md"` |
| `texts/` | what the app says in other languages. `t "Add to cart"` in the code, and `fennec texts de` makes the file for German |
| `test/` | what needs a server or a browser; all other tests stand in the file they test |

Subfolders are yours. The packages from opam stand in `dune`, and that is all you ever write there. Those that no browser can have, a driver or a client
of somebody's API, go into a second library beside `packages`, with the name `server_packages`.

## Addresses

`index.mlx` is `/`, `about_us.mlx` is `/about-us`, `products/id_.mlx` is `/products/:id`, and `docs/rest__.mlx` is all below `/docs/`. A link is a
function that the compiler checks: `Paths.Main.products_id ~id:"7"`. A `.ml` file is an address for machines:

```ocaml
(* web/apps/main/health.ml *)
let access = public
let get ~conn () = Conn.json conn {|{"ok":true}|}
```

`layout.mlx` stands around the pages of its app, forms too, and one in a folder stands within it around
the pages of that folder. `not_found.mlx` is for what is not there, `style.css` is the frame.

**Who may open it** stands there too. A layout says it for its whole app, `let access = public` or `let access = signed_in`, and a page adds what it
needs itself: `let access = may Access.publish`, or a function that proves it, `let access ~id = Access.own_order ~id`. With `opened public` a page is
open below a closed layout, as the one for signing in.

**Another app** is another folder in `web/apps/` with a `layout.mlx`. It gets a script of its own, and shares the components. In `server.ml` its name
goes beside the first one, `[ Routes.main; Routes.admin ]`, if its layout says where it is, `let base = "/admin"`; or into an endpoint
of its own, `Fennec.endpoint "admin" ~hosts:[ "admin.example.com" ] [ Routes.admin ]`.

## A page with a form

What it asks, how it looks and what happens with it are one file. The rules hold in the browser and on the server, and what is wrong stands beside
its field, with what was typed still there. It works without JavaScript.

```ocaml
(* web/apps/main/contact.mlx *)
type t = {
  email : string; [@trim] [@non_empty] [@email]
  text : string; [@trim] [@non_empty] [@max_len 2000]
}
[@@deriving model]

let view () (f : Form.ctx) =
  <form method="post">
    {Form.flash f}
    <input name="email" attrs=(Form.input_attrs Fields.email) value=(Form.value f "email") />
    {Form.error f "email"}
    <textarea name="text" attrs=(Form.input_attrs Fields.text)>{Form.value f "text"}</textarea>
    {Form.error f "text"}
    <button>Send</button>
  </form>

let submit () (sent : t) =
  redirect (Paths.Main.contact ()) ~flash:("Thank you, " ^ sent.email)
```

What `access` has proved comes first in each of these functions, and is `()` where it proves nothing. So the order, or who is signed in, is asked for
once: with `let access ~id = Access.own_order ~id` it is `let view order (f : Form.ctx) = …` and `let submit order (sent : t) = …`. A page that fetches more
has a `load`, `let load order = render (…)`, and its `view` gets that. Who wants the request itself adds `~conn`, and a part of the address is `~id`.

## Live data

A record is the collection:

```ocaml
(* collections/note.ml *)
type t = {
  id : string;
  text : string;  [@trim] [@non_empty] [@max_len 500]
  at : float;
}
[@@deriving collection ~name:"notes"]
```

A publication is what a component shows of it, and who may see that:

```ocaml
(* web/publications/notes.ml *)
let access = public
let query () = Note.query ~sort:Note.([%sort at desc]) ()
```

A method is a function that runs on the server. What the browser sends has a name and a type, and then comes what `access` has proved:

```ocaml
(* web/methods/add_note.ml *)
let access = public
let call ~(text : string) () : Note.t = Note.create { Note.id = ""; text; at = now () }
```

And a component has the rows like a list, which changes on every screen when the database does:

```ocaml
(* web/components/note_list.mlx *)
let make () =
  let draft = signal "" in
  let notes = Notes.live () in
  <section>
    <input placeholder="A note" value=(!draft) onInput=(draft := target_value ()) />
    <button onClick={ignore (Add_note.call ~text:!draft); draft := ""}>Add</button>
    <ul>{each !notes (fun (n : Note.t) -> <li key=(n.id)>{n.text}</li>)}</ul>
  </section>
```

For notes of one's own, `let access = signed_in` in both files, `let visible me = Note.([%q author = me])` in the publication, and `me` in the place of `()` in the method. A `let optimistic ~text = …` beside `call` is what the browser shows until the server has answered.

## What belongs together

A workflow happens completely or not at all, and two at the same time do not get into each other's way. What follows from it runs once it is done:

```ocaml
let[@workflow] place_order email slug =
  match Product.(find_one [%q slug = slug]) with
  | Some p when p.stock > 0 ->
    ignore (Product.save { p with stock = p.stock - 1 });
    Order.create { Order.id = ""; email; slug }
  | _ -> raise (Sold_out slug)

let[@after place_order] confirm (o : Order.t) = ignore (Fennec.Mail.send (Mails.confirmation o))
let[@cron "0 7 * * 1"] every_monday () = Reports.send_all ()
```

Under `fennec dev` each mail lands at `/_fennec/mailbox`.

## In production

`MONGO_URL` says where the data is, `MAIL_URL` where mails go, and `FENNEC_SECRET` is what sessions are signed with. `fennec release` prints all of it.

`fennec discover "send a mail"` finds what there is for a task, `fennec routes` lists every address and who may open it, and `fennec doctor` what is missing on this machine.
|tmpl}

let files ~name =
  [ ("dune-project", dune_project ~name);
    ("dune-workspace", Doctor.workspace);
    ("dune", dune);
    (App_dune.path, App_dune.text);
    (".gitignore", gitignore);
    ("README.md", readme ~name);
    ("server.ml", server_ml);
    ("web/theme.css", theme_css);
    ("web/apps/main/layout.mlx", layout_mlx);
    ("web/apps/main/index.mlx", index_mlx);
    ("web/apps/main/not_found.mlx", not_found_mlx);
    ("web/apps/main/style.css", style_css);
    ("web/components/welcome.mlx", welcome_mlx);
    ("web/components/counter.mlx", counter_mlx);
    ("public/favicon.svg", favicon_svg);
    ("public/robots.txt", robots_txt) ]

(* that it builds, serves and lives on in the browser is in examples/site/test/system/new_app_test.ml *)
let%test "a new app is one as Fennec reads it, with a name that opam takes" =
  let model = Hunt_unit.with_files (files ~name:"My-Den") Fennec_layout.Model.read in
  List.map (fun (app : Fennec_layout.Model.app) -> (app.name, List.length app.pages, app.not_found, app.style)) model.apps = [ ("main", 1, true, true) ]
  && List.map fst model.shared = [ "Counter"; "Welcome" ] && model.theme && model.icons = [ "favicon.svg" ]
  && Hunt_unit.contains (dune_project ~name:"My-Den") "(name my_den)" && Doctor.text_declares_dialect (dune_project ~name:"x")

(* a project name must be a sane directory name: no slashes / leading dot / control chars. And the package gets it: opam wants
   a letter in there *)
let valid_project_name (s : string) : bool =
  s <> "" && s.[0] <> '.' && s.[0] <> '-'
  && String.exists (fun c -> c >= 'a' && c <= 'z') (Scaffold.lib_name_of s)
  && String.for_all (fun c -> c <> '/' && c <> '\\' && c <> '\000') s
  && not (String.contains s ' ')

let dir_is_empty dir =
  match Sys.readdir dir with [||] -> true | _ -> false | exception _ -> true

let run ?(in_dir = Sys.getcwd ()) name =
  let refuse fmt = Printf.ksprintf (fun why -> Printf.eprintf "fennec new: %s\n" why; 1) fmt in
  let target = Filename.concat in_dir name in
  if not (valid_project_name name) then refuse "%S is no name for a project: letters, digits, - and _, with a letter among them" name
  else if Sys.file_exists target && not (dir_is_empty target) then refuse "%s is there already and not empty. Take another name, or remove it" target
  else begin
    (* an older program would write what the installed libraries refuse *)
    Option.iter (Printf.eprintf "fennec new: warning: %s\n%!") (Version_skew.check ~root:in_dir ());
    let files = files ~name in
    List.iter (fun (file, text) -> Scaffold.write_file (Filename.concat target file) text) files;
    Printf.printf "%s/ is there:\n" name;
    List.iter (fun (file, _) -> Printf.printf "  %s\n" file) files;
    Printf.printf "\n  cd %s\n  fennec dev\n\nREADME.md says where things go.\n%!" name;
    0
  end
