<img src="https://raw.githubusercontent.com/Anonyfox/fennec/main/.github/scene.png" alt="fennec. OCaml, from the database to the browser. A fennec with enormous ears sits on a dune before the sun.">

**The fennec is the smallest of all foxes, and it lives where nobody else can.** Fennec is a whole web app in one language: the database, the server and what people see in the
browser are OCaml, in one project, checked together. What Meteor made easy, without what made it slow.

- **Write it once.** One type is the document in the database, the check of a form, the message on the wire and the row on the screen. Rename a field, and the compiler shows every place.
- **Live by itself.** What changes in the database changes on every screen that shows it. You write no socket, no cache and no refetch.
- **Fast to change.** Save a file and see it in the browser in less than half a second, and the tests beside the code have run by then.
- **Fast to run.** One server on a laptop renders and sends 18,000 blog pages a second, without a cache. Pages arrive as finished HTML.
- **Easy to run.** The release is one file with the database, the web server and the certificates in it. Copy it to the smallest machine you can rent and start it.
- **Made for agents too.** Coding agents get the verdict of the compiler and of the tests inside of the edit itself, and find what there is by asking `fennec discover`.

## Start

Fennec needs OCaml 5.4 or later, on macOS or Linux.

```sh
opam install fennec hunt
```

The first time takes some minutes, for opam compiles the database and all that is below it. The bundler comes ready-made, and there is no Node in it.

```sh
fennec new den
cd den
fennec dev
```

Open http://localhost:4000, change a word in `web/components/welcome.mlx`, and look at the page.

## A live app in five files

A collection is a record. Its rules stand beside its fields, and hold in the browser, on the server and in the database:

```ocaml
(* collections/note.ml *)
type t = {
  id : string;
  text : string;  [@trim] [@non_empty] [@max_len 500]
  at : float;
}
[@@deriving collection ~name:"notes"]
```

A publication says who may watch what. A method is a function that runs on the server, and beside it stands what the browser shows until the server has answered:

```ocaml
(* web/publications/notes.ml *)
let access = public
let query () = Note.query ~sort:Note.([%sort at desc]) ()
```

```ocaml
(* web/methods/add_note.ml *)
let access = public
let call ~(text : string) () : Note.t = Note.create { Note.id = ""; text; at = now () }
let optimistic ~text = Note.create { Note.id = ""; text; at = now () }
```

A component has the rows like a list, which changes on every screen when the database does, and calls the method like a function:

```ocaml
(* web/components/note_list.mlx *)
let make () =
  let draft = signal "" in
  let notes = Notes.live () in
  let add () =
    ignore (Add_note.call ~text:!draft);
    draft := ""
  in
  <section>
    <input placeholder="A note" value={!draft} onInput={draft := target_value ()} />
    <button onClick={add ()}>Add</button>
    <ul>{each !notes (fun (note : Note.t) -> <li key={note.id}>{note.text}</li>)}</ul>
  </section>
```

A page is a file, and this one is `/notes`:

```ocaml
(* web/apps/main/notes.mlx *)
let () = Head.title "Notes"
let view = <main class="page"><Note_list /></main>
```

Open it in two windows, and write in one of them. For notes of one's own it is `let access = signed_in` in both, `let visible me = Note.([%q author = me])` in the publication, and `call ~text me`: what `access` has proved goes to the others.

## What comes with it

**Work that happens completely or not at all.** A workflow is a function in a transaction. What follows from it runs once it is done, and what has a time runs on time:

```ocaml
let[@workflow] order email slug =
  match Product.(find_one [%q slug = slug]) with
  | Some p when p.stock > 0 ->
    ignore (Product.save { p with stock = p.stock - 1 });
    Order.create { Order.id = ""; email; slug }
  | _ -> raise (Sold_out slug)

let[@after order] confirm (o : Order.t) = ignore (Fennec.Mail.send (Mails.confirmation o))
let[@cron "0 7 * * 1"] every_monday () = Weekly_mail.send_all ()
```

**Accounts.** Passwords, passkeys, OAuth, OpenID Connect, SAML and SCIM, second factors, organisations and roles, for whole pages and single methods.

**Forms** that check in the browser and on the server by the same rules, and work without JavaScript. **Mails** written as components, with a mailbox to look at them while you develop.

**Apps for the phone.** One declaration makes the app installable, and it keeps working without a network: what was written meanwhile is sent when there is one again.

**Islands.** A site that is only to be read ships no JavaScript, and an island on it brings life to just that part.

## The program

| | |
| --- | --- |
| `fennec new` | A new app that runs, with tests |
| `fennec dev` | The server, and every edit in the browser at once. Coding agents get the verdict of each edit after `fennec agent attach`, once on a machine |
| `fennec test` | The tests in the code; `http`, `browser` and `system` test the running app, in a real browser if need be |
| `fennec discover "send a mail"` | What there is for a task, with an example |
| `fennec console` | The app at a prompt, with its data |
| `fennec release` | One file for production, also for Linux from a Mac |
| `fennec image` | Pictures, icons and favicons in every size and format |
| `fennec texts de` | What the app says, `t "Add to cart"`, as a file to be translated into German |
| `fennec routes` | Every address, its file and who may open it |
| `fennec doctor` | What is missing on this machine, and how to get it |

An app is a plain dune project, and the editor knows `.mlx` files through `ocamllsp`. More about the program is in [cli/](cli/README.md).

## Eight apps to start from

Each is complete, has tests, and says in its `CONCEPT.md` what it shows: a [brochure](examples/brochure) without JavaScript, a [blog](examples/blog), an [API](examples/api), a
[chat](examples/chat), a [shop](examples/shop), a [marketplace](examples/marketplace), a [service with teams and plans](examples/saas) and a [CRM](examples/crm). With them is
[site](examples/site), where every feature is used once.

## The family

Fennec stands on four packages. Each is of use without it, in any OCaml project:

| | |
| --- | --- |
| [**hunt**](https://github.com/fennec-ml/hunt) | Every kind of test, from one function to a real browser |
| [**burrow**](https://github.com/fennec-ml/burrow) | MongoDB in memory, in the browser, on disk or on a server |
| [**paw**](https://github.com/fennec-ml/paw) | The web server: HTTP/1.1, HTTP/2, websockets, automatic HTTPS |
| [**fur**](https://github.com/fennec-ml/fur) | Components that render on the server and live on in the browser |

## Work on Fennec

Here the bundler is compiled, which takes Go. opam brings the rest, Rust as well.

```sh
git clone https://github.com/Anonyfox/fennec
cd fennec
opam install . --deps-only --with-test
dune build @gate
```

`test/installed.sh` installs Fennec as opam does, starts a new app with the files from above, and releases it; `test/container.sh` does so for Linux. How the parts work is written in
[docs/internal/](docs/internal), and [CHANGES.md](CHANGES.md) says what is new.

MIT licensed.
