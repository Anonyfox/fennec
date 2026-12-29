let render () =
  String.concat "\n"
    [ "# Fennec";
      "";
      "Fennec is an OCaml fullstack framework built on plain dune projects. Use the CLI as the source of truth for task discovery, builds, dev feedback, tests, docs, and application agent feedback.";
      "";
      "## Start Here";
      "";
      "```sh";
      "fennec                         # print this guide";
      "fennec discover \"TASK\"         # find the Fennec way before editing";
      "fennec dev                     # discover and run the app with live reload";
      "fennec console                 # REPL with the whole app + framework loaded (no HTTP)";
      "fennec test                    # fast unit gate";
      "fennec test all                # unit -> http -> browser -> system -> docs";
      "fennec test docs               # doc coverage, warn-only by default";
      "fennec build INPUT...          # native JS/CSS/SCSS bundling";
      "fennec release                 # build + verify + stage a production deployable";
      "fennec image in.jpg out.webp   # convert/resize/favicon images (no ImageMagick)";
      "fennec routes                  # every address, its file and who may open it; ! marks an id that nobody has looked at";
      "fennec doctor                  # what is missing on this machine, and what is wrong with the app";
      "```";
      "";
      "The project remains a normal dune project. `fennec` adds source-backed task discovery, restart/livereload, native asset bundling, app test orchestration, doc coverage, and agent-facing feedback.";
      "";
      "## Before Editing";
      "";
      "Ask the shipped framework snapshot what public path to use. This is task discovery, not symbol lookup.";
      "";
      "```sh";
      "fennec discover \"protect admin route with basic auth\"";
      "fennec discover \"build an SSR page with a local counter\"";
      "fennec discover --browse Paw";
      "fennec discover --why ID";
      "```";
      "";
      "Use the answer, starter snippet, receipts, and `Next` commands before guessing APIs from memory or model training data.";
      "";
      "## Where Things Go";
      "";
      "A file is one thing: its folder says what kind, its name says which. A file that is there works. You write no dune files (the packages from opam stand in the `dune` at the root, `.fennec/app.dune` is generated) and register nothing, except that `server.ml` names the apps. Subfolders are yours, and a module is used by its name from everywhere.";
      "";
      "- `collections/` what is stored: a file per collection with its type, its rules and its indexes.";
      "- `lib/` functions and types that need nothing else: money, dates, a file format, a form's type that two pages share.";
      "- `workflows/` what the app does, on the server: every change of several things, schedules, reactions, and reads that several places need.";
      "- `services/` what the server is able to do and knows nothing of the app: a payment provider, a PDF.";
      "- `migrations/` what is done to data that is already out there, and the first data of production. `seed/` what an empty database of development begins with.";
      "- `web/apps/<app>/` all that has an address, at the path of its address: pages, forms, and addresses for machines.";
      "- `web/components/` parts of pages, each with its `[%%style]` and its inline tests in the same file.";
      "- `web/publications/` what components show live: which rows, and who may see them. `web/methods/` what components do on the server. Both are there for every component as soon as the file is.";
      "- `web/emails/` mails, written like pages: `subject` and `view`. `web/theme.css` the colours and fonts of everything. `public/` files, served as they are. `private/` files that only the server reads (articles, prompts, price lists): `let prompt = Fennec.Private.file \"prompts/support.md\"`, `let articles = Fennec.Private.folder \"articles\"` (each with its name, so that of a visitor is looked up with `List.assoc_opt` and leads nowhere else). They are in the program, and a name that is not there stops the start and says which one is.";
      "- `texts/` what the app says in other languages, a file each: `texts/de.po`. See Languages.";
      "- A known name with one letter wrong (`privat/`, `let subjcet`, `[@evry]`) is an error that says which one is meant, never a file or a value that nobody looks at.";
      "- `test/{core,http,browser,system}/` what needs a database, a server or a browser; every other test stands in the file that it tests.";
      "";
      "## Pages and Addresses";
      "";
      "- **The path is the address**: `index.mlx` is `/`, `about_us.mlx` is `/about-us`, `products/id_.mlx` is `/products/:id` with `id` at hand in the page (as it is meant: `grün` of `/tags/gr%C3%BCn`), `docs/rest__.mlx` is all below `/docs/` with the tail in `rest`; look it up, and on a miss call `not_found ()`. The more specific address wins. A part that is a secret is called one, `invite/token_.mlx` or `reset_token_.mlx`: the log then has `/invite/:token` and never its value.";
      "- **Links are functions**: `Paths.Shop.products_id ~id:p.id`, from pages, components, workflows and mails alike, so a page that is gone is a type error. Never write an address of your own app as a string.";
      "- `layout.mlx` stands around the pages of an app and shows them with `{outlet ()}`, around its forms and what is not there too: never draw the frame in a page. Around a page with a script of its own, or with none, it is HTML, so what has to work there is a link or a form. The document around it is the framework's; `Head.…` in a layout or a page adds to its head. A `layout.mlx` in a folder stands within that one around the pages of the folder, as the tabs around all settings: `settings/layout.mlx`. It has an `access` if it needs one, which is asked for every page, form and address below it, and it stays from one of its pages to the next with what was typed in it. A frame for a few pages of a folder is a component; only a layout says `{outlet ()}`, and hands it to a component as a child. `not_found.mlx` is the page for what is not there, `error.mlx` for whatever else goes wrong (`let view ~status ~why = <main>…</main>`: a refusal's reason, or a failure), and `style.css` the frame's look. A program gets both as JSON, `{\"error\": …, \"status\": …}`.";
      "- **Who may open it** is `let access` at the top of a file: `let access = public`, `signed_in`, `may Access.publish` (a permission of the app's policy), `in_role …`, or a function that proves it, `let access ~id = Access.own_order ~id` (in `workflows/access.ml`, for the reads and writes to use too). Every layout and every `.ml` address has one; a page has one where it needs more than its layout. An id in an address or an argument is somebody's: prove it, or let the function take who asks and look there. A warning at the save names the one that does neither, and `let access ~id:_ = signed_in ()` says that all of them may. All are asked, the layout first; `let access = opened public` is a page that the layout is not asked for, as the login. A guest goes to the app's `/login` and comes back, somebody else gets a 403, `not_found ()` is a 404. In a live app a click on such a page loads it, so the server is asked there too. The socket is closed with the live apps of its endpoint.";
      "- **What `access` has proved is the first argument** of `load`, `submit`, every action and every address, and of the `view` of a page without a `load`, or of a layout of a static app: `let access ~id = Access.own_order ~id`, then `let view order (f : Form.ctx) = …` and `let submit order (t : t) = …`. It is `()` where nothing is proved. Never look the person or the record up again. A part of the address is `~id` for any of them, and the request `~conn` for any but `view`.";
      "- **A page is `view`**. With `let load order = …` before it the server fetches more and `view` gets that; it answers `render data` or `redirect url`, and `not_found ()` ends it with a 404. With a `type t` of what it gives, the page lives on in the browser and only that reaches it; without one it is HTML only. With `submit` it is a form, and `view` gets the form last. In a live app a page without a `load` is drawn in the browser too, so its `view` takes no proof: publish the data, or let a `load` fetch it.";
      "- **An address for machines** (JSON, a webhook, a feed, an export) is a `.ml` in the same tree: `let get ~slug ~conn () = …`, `let post ~conn key { url; slug } = …`, `let delete ~slug ~conn key = …`; `sitemap_xml.ml` is `/sitemap.xml`. The second plain argument is what is sent, the `type t = { url : string [@url]; … } [@@deriving model]` of the file: with a mistake in it the answer is a 422 that names the field, before your code runs. `let[@limit 20, 10.] post …` is twenty at once and then ten a second for each user, key or address, and `[@max_body 1_000_000]` its size. `Respond.bson ~status` answers, and `refuse ~status:409 \"This name is taken\"` says no from any depth. An app of only such files needs no layout. See examples/api.";
      "- **Another app** is another folder in `web/apps/` with a `layout.mlx`: a script and a stylesheet of its own, the components shared. `server.ml` names it in the list of an endpoint, `Fennec.endpoint \"web\" [ Routes.shop; Routes.admin ]`, below `let base = \"/admin\"` in its layout, or an endpoint of its own with `~hosts:[ \"admin.example.com\" ]`. One that is shown nowhere stops the start, and `fennec doctor` tells it before. The log, security headers, files, session, CSRF and the live socket are in every endpoint: never mount them. A paw of your own goes into `~around:[ … ]`. A form or a page with a `load` may have a second address, guarded and framed as the first: `Fennec.endpoint \"web\" ~also:[ (\"/dens/:id/edit\", \"/new\") ] [ … ]`, where `Fur.param \"id\"` says which. When a page moves, the old address goes into `~moved:[ (\"/products/:id\", \"/p/:id\"); (\"/blog/*\", \"/articles/*\") ]`.";
      "";
      "**A form is one file**: its type, its markup and what happens with it. The rules of the type hold in the browser and on the server, what is wrong stands beside its field, and it works without JavaScript. The endpoint needs `Paw.Session.make ()` and `Paw.Csrf.make ()`, which a new app has.";
      "";
      "```ocaml";
      "(* web/apps/main/contact.mlx *)";
      "type t = { email : string [@trim] [@non_empty] [@email]; text : string [@trim] [@non_empty] [@max_len 2000] } [@@deriving model]";
      "";
      "let view () (f : Form.ctx) =";
      "  <form method=\"post\">";
      "    {Form.flash f}";
      "    <input name=\"email\" attrs=(Form.input_attrs Fields.email) value=(Form.value f \"email\") />{Form.error f \"email\"}";
      "    <textarea name=\"text\" attrs=(Form.input_attrs Fields.text)>{Form.value f \"text\"}</textarea>{Form.error f \"text\"}";
      "    <button>Send</button>";
      "  </form>";
      "";
      "let submit () (sent : t) = redirect (Paths.Main.contact ()) ~flash:(\"Thank you, \" ^ sent.email)";
      "```";
      "";
      "An edit form starts from its stored record, typed: `let f = Form.prefill f codec { title = l.title; region = l.region; … }` (the form's own record — the codec writes enums as slugs, numbers as digits), then `value=(Form.value f \"title\")` / `checked=(Form.checked f \"remote\")` show it, and after a refused POST exactly what was typed; one lone field may take `~initial:\"…\"` instead. Every further button or form of a page is a `let%action` in the SAME file, never a route in `server.ml`: `let%action remove ~user me = ignore (Team.remove me user); stay ~flash:\"Removed\" ()`, and in the view `<form method=\"post\" action=(remove ~user:m.user)><button>\"Remove\"</button></form>`. Labelled arguments stand in the link, those behind the proof are form fields by name (`(role : Mate.role)`) or the whole form (`(t : Invite.t)`); it ends in `stay ()` (back to the page), `redirect url` or `page view`, and a refusal is the page's alert. A component has its own the same way (\"add to cart\" is ONE file, `add_to_pack.mlx`): it says itself who may, `let access = …` above the actions, and `stay ()` leads back to whatever page it stands on; what depends on the page's own `access` it takes from the page as a function. `let%action[@limit 5, 1. /. 60.] report …` or `let[@limit …] submit …` = five at once, then one a minute, for each visitor; `let[@max_body 20 * 1024 * 1024] submit …` for uploads above 8 MB. Never hand-roll a \"typed, else stored\" helper or `string_of_int` an initial. After a POST the outcome rides in the flash: `redirect ~flash:\"Saved\" url` / `~alert:\"Not possible while it is pending\"` , read on the next page with `Fur.flash ()` / `Fur.alert ()` (`Form.flash f` renders both) — never put a message in the URL (`?done=…`: anyone could link your page saying anything).";
      "";
      "**With or without a script.** An app has one script with all its pages, which live on in the browser: routing, live data. A content site (marketing, docs, a catalog) says `let static = true` in its `layout.mlx`; its pages, and those with a form, send no JavaScript at all, except for islands. A component becomes an island by declaring `let island = Island.v __FILE__ codec make` (props are a `[@@deriving model]` record, `make (p : t) ()`) or `Island.plain __FILE__ make` (no props); a page embeds it like an element, its props as attributes: `<Oracle.island deck=(cards) />` (a plain island: `<Ping.island />`; a non-record props value: `<Echo.island props=(v) />`) — a missing/unknown prop is a compile error. All islands are one script, loaded only by a page that shows one. What an island shows belongs into the address where somebody may want to send it: `readdress (Fur.Url.with_query (pathname ()) [ (\"date\", day) ])`, and `query \"date\"` reads it on both sides. What several on one page share is a signal of the render: `let day = Per_render.key ()`, then `Per_render.get_or day (fun () -> signal …)`. Every other component of a static app is drawn by the server alone, so it may read what the server has: a file of `private/`, a workflow. See examples/brochure. A page's head, from anywhere in its tree (the deepest wins), in a page as `let () = Head.title …` above its `view`, which runs with each drawing: `Head.title`, `Head.description`, `Head.meta ~property:\"og:title\" t`, `Head.link ~rel:\"canonical\" url`, structured data as a document `Head.json_ld (Bson.doc [ (\"@type\", Bson.str \"Product\"); … ])` (encoded and script-safe by the framework — never a hand-built JSON string), and `not_found ()` for a real 404.";
      "";
      "## Languages";
      "";
      "An app in one language writes its texts into its markup, and `let lang = \"de\"` in its layout says which one that is. An app in several says each text with `t`, in the language that the code is written in:";
      "";
      "```ocaml";
      "<h1>{t \"Your cart\"}</h1>";
      "<p>{t \"Hello {name}\" ~name:user.name}</p>";
      "<p>{t \"{n} item\" ~many:\"{n} items\" ~n:(List.length items)}</p>";
      "<p>{t \"I accept the <a>terms</a>\" ~a:(fun words -> <a href=(Paths.Shop.terms ())>{words}</a>)}</p>";
      "<input placeholder=(t \"Search\") />";
      "```";
      "";
      "- `fennec texts de fr` begins a file for each language, and `fennec texts` puts in what is new: every text with its places, still without a translation. Translate it there; the files are those of gettext, so Poedit and Weblate take them too. The save names what has no translation yet, and until then the page says it as the code does. A `{name}` that one side lacks is an error.";
      "- A sentence is one text, never put together of pieces: other languages have another order. `t` takes a text in quotes and nothing computed, so that all are known; what is stored in the database is no text of the app. The same word with two meanings: `t \"Open\" ~context:\"state of an order\"`. `t` belongs into functions and views, not into a value that is made when the program starts: that is an error.";
      "- **Whose language** it is, the first that says so: the address, `let lang` in the layout (a constant, or `let lang () = …` for what somebody has chosen in their account), a link to `?lang=de`, which is kept, and the browser. For pages that a search engine shall find, put them below a folder `lang_/`: `web/apps/site/lang_/pricing.mlx` is `/de/pricing`, `/` leads to the visitor's own, each page names the others in its head, and the links take it as every part: `Paths.Site.lang_pricing ~lang`. A menu is `each (Texts.all ()) (fun l -> <a href=(Texts.here l)>{l}</a>)`: this page in each language; `Texts.lang ()` is the one of now.";
      "- **The address is translated, too**, and the code never sees it: below `lang_/` each part of an address is a text with the context `address`. `msgctxt \"address\" msgid \"zodiac\" msgstr \"sternzeichen\"` in `texts/de.po` makes `/de/sternzeichen` of `lang_/zodiac/index.mlx`. `fennec texts` puts the names of the pages in, and one without a translation stays as it is. What fills a part is added by hand: with `aries` → `widder`, `zodiac/sign_.mlx` is `/de/sternzeichen/widder` and has `~sign:\"aries\"`, so records have one id and no slugs. `msgid \"planets/moon\"` is for the moon behind `planets` only. `Paths`, the head, `~moved` and the router of a live app all say it that way, and `/de/zodiac/aries` leads there with a 301.";
      "- Mails: `Welcome.send_to ~lang:user.lang address`, or `let lang` in the mail, or that of whoever has caused it. A method answers in the language of the page that calls it. A schedule or a test says it: `Fennec.Texts.during \"de\" (fun () -> …)`.";
      "- What Fennec itself says (a rule of a form that is broken, a refused login, no connection) stands in the same files, translated already for German, French, Spanish, Italian, Dutch, Portuguese and Polish. An app only in German gets that with `let lang = \"de\"` and `fennec texts de`. Days: `Fur.Time.long`, `month_day` (\"March 21\"), `short` and `ago` speak the language by themselves; numbers: `Texts.number ~decimals:2 12.5`.";
      "- A page loads its one language, beside its script, and of that only what the script says.";
      "";
      "## Live Data";
      "";
      "The Meteor loop — collection, publication, subscription, method with an optimistic twin — over one DDP socket. A new app has it wired; examples/chat (Yipchat) is the full reference.";
      "";
      "- **Collection**: one record per file in `collections/` with `[@@deriving collection ~name:\"rooms\"]` (validation attrs like `[@trim] [@non_empty] [@max_len 32]` — on a list each item, while `[@min_items 1] [@max_items 3]` bound the list; `[@default 1]` is what a document has that was written before the field was there; `[%index name]`; `[%index unique slug]` is the rule that a slug is taken once, and a write that breaks it says \"is already taken\" beside that field of the form, or as the method's 422 — never look first whether it is free, for two at once would both find it so). Isomorphic: the server writes it, the browser reads it. A closed set is a variant, not a string: `type stage = Lead | Won [@label \"Closed — won\"] [@@deriving model]` stores `\"lead\"`/`\"won\"` (`[@name \"…\"]` overrides) and derives `stages`, `stage_slug` (the wire word — a `<select>`'s value), `stage_of_slug`, `stage_label` (`[@label]`, else the constructor) — never hand-write those.";
      "- **A component of a live page reads what its page watches**, on the server as in the browser: `Card.where …` there finds what a publication has sent and nothing else, and nobody's page can hold more. All of the database is for `access`, `load`, `submit`, actions, methods, publications, and the pages of an app with `let static = true`. A component that only such pages and forms show may read there too: the browser gets nothing of what no live page and no island shows. Drawing changes nothing: a write in a `view` or a component is refused.";
      "- **Publication**: one file each in `web/publications/`, both sides in one: `let access = signed_in` (who may; it never reaches the browser), and `let query ~(room : string) ~(limit : int) = Message.query ~where:Message.([%q room = room]) ~sort:Message.([%sort at desc]) ~limit:(min limit 500) ~total:true ()`. The arguments always have a name and a type, `()` where there are none. A component then has `Messages_in_room.live ~room ~limit`, a signal of the rows (render `!rows`): in the first HTML, and from then on as they change. `Messages_in_room.ready ~room ~limit` says whether the server has sent them, and with `~total:true` there is `.total` for how many there are in all. `access` is what a page has too: `public`, `signed_in`, `may Access.post`, or a function that proves the very thing, `let access ~room = Access.member ~room`. What it returns goes to the two others, which only the server has and which need not be there: `let visible me = Note.([%q author = me])` narrows the rows to those that this viewer may see, and `let show me (note : Note.t) = { note with secret = \"\" }` is a row as they may see it. A `query` cannot know who asks, since the browser runs it too: say it in `visible`. Large documents: name the part beside the model, `let card = [%fields name; city; score]`, and end the query with `|> Pulse.fields Den.card`: nothing else is sent, and the rows are objects (`d#name`). To change the arguments, key the component by them so it remounts; \"load older\" is the same with a bigger limit. The page connects by itself. What the server refuses never becomes ready: `Pulse.refused ()` is a signal of these, `[ (\"messages_in_room\", (\"403\", \"Members only\")) ]`, and the browser's console and the server's log say it too.";
      "- **Rights count at once.** What `access` and `visible` have read is watched: whoever gets another role, joins a team or leaves it has their open pages put right, and a page that is nothing for them any more says so. Nothing has to be written for that.";
      "- **Queries**: Outside the collection's own file `[%q]` needs the local open; the left of a comparison is always the field, the right the value, so a variable may share the field's name (`[%q room = room]`). `[%q]` reads as OCaml: `f = v` (`<>` `<` `<=` `>` `>=`), `List.mem status [ Paid; Shipped ]` (one of), `has tags \"urgent\"` (a list field contains), `contains title typed` (a search for what somebody typed: any case, `(` is only a sign, and nothing typed yet is every document), `title =~ \"^Den\"` (a pattern of yours, never something typed), `not q`, `&&`, `||` — never hand-build a `Filter.raw` `$in`; `[ Filter.none ]` matches nothing.";
      "- **Read once on the server** (a workflow, a page's `load`): `Den.(where ~sort:[%sort score desc] ~limit:50 [%q city = city])`, `find_one`, `count`; a part of large documents with `Pulse.project Den.collection Den.card ~where:… ~limit:50 ()`. Of a long list inside a document `[%fields name; slice visits 5]` takes the first five and `[%fields name; matched visits]` only the element that the query has found. Sums, counts by group and charts are the database's work, never a fold over all documents: `Pulse.aggregate Visit.collection Row.codec ~where:Visit.([%q at >= since]) [ …MongoDB's stages… ]`, its rows read by a small model (`type t = { source : string; [@key \"_id\"] visits : int } [@@deriving model]`). Over many documents `let () = [%index columns (source, at)]` beside the model makes that ten times less work: all fields that such a calculation asks for, side by side.";
      "- **Method**: one file each in `web/methods/`: `let access = signed_in`, `let call ~(room : string) ~(body : string) me : Message.t = …` (what the browser sends, by name and type, then what `access` has proved, `()` for `public`; its return type is what comes back), and, where the page should not wait, `let optimistic ~room ~body = …`, the same model verbs on the rows that the browser has. Nothing of `access` and `call`, nor what only they use, is in the browser. A component calls `Send_message.call ~room ~body`, a signal: `None`, then `Some (Ok message)` or `Some (Error (code, reason))`. What goes over the wire is a `string`, `int`, `float`, `bool` or `unit`, a type with `[@@deriving model]`, or a list or an option of these. `forbidden \"…\"`, `not_found ()` and `invalid \"…\"` refuse. `let[@limit 10, 1.] call …` lets each caller do it 10 times at once and then once a second: never hand-roll that. Do the work in `workflows/` where a form or a schedule does it too.";
      "- **Accounts in a component**: `module Accounts = Fennec_accounts_client`; `Accounts.current_user ()` is a signal; `Accounts.create_user (Accounts.default ()) ~username ~password ()` / `login_with_password` / `logout` ride the page's socket.";
      "- **Lifecycle**: `on_mount f` (also for components mounted later by a re-render), `every 15. f` (an interval owned by the component), `watch f` (returns its disposer — pass it to `on_cleanup`), `Fur.now ()` (one clock on both sides; show it with `Fur.Time.date`/`clock`/`short`/`month_day`/`long`/`iso`/`rfc822`/`ago ~now`, read a typed day with `Fur.Time.parse`, span with `Fur.Time.days 7` — UTC, identical on server and browser, never `Unix.gmtime` in a view; links with filter state: `Fur.Url.with_query \"/search\" [ (\"q\", q); (\"page\", \"\") ]` leaves unset values out, `Fur.Url.encode` a `?next=`, `Fur.Url.parse` back — `Fur.href` is reverse routing by route name, not a query builder), `Fur.query \"slow\"` (search params, isomorphic + reactive).";
      "- **Installable/offline**: `Fennec.endpoint \"web\" ~pwa:(Fennec.Pwa.v \"Name\" ~icons) [ Routes.web ]` in `server.ml` — the manifest, the worker and what it keeps are made from it, and the socket then persists itself (snapshots + a write outbox), no client code.";
      "- **Debugging live data**: `localStorage[\"fennec.ddp.debug\"] = \"1\"` + reload logs every DDP frame; under `fennec dev` the embedded DB answers mongosh at the URL the ready banner prints (27017, or the next free port when another dev server holds it). A two-user browser test: `let other = another ~name:\"vulpes\" page`.";
      "";
      "## Dev Loop";
      "";
      "Run:";
      "";
      "```sh";
      "fennec dev";
      "```";
      "";
      "After each save: the types are checked, the tests it concerns run, open pages take over a changed component or load again, and a new server answers, all within about 0.1 s. With an error in the code the last good server goes on answering. Dune builds the same in the background, so nothing here needs `fennec`: `dune build` makes the whole app.";
      "";
      "Useful variants:";
      "";
      "```sh";
      "fennec dev --dry-run";
      "fennec dev --port 9000";
      "fennec dev --clean";
      "```";
      "";
      "When `MONGO_URL` is unset, `fennec dev` generates a zero-config `burrow://` URL — a durable embedded database (data survives restarts) with a live mongosh-compatible endpoint, no external process. An explicit `MONGO_URL` (`:memory:` / `burrow://` / `mongodb://`) always wins.";
      "";
      "## Console";
      "";
      "`fennec console` boots the whole app — framework, your libraries, the data backend (the persistent burrow in dev) — into an OCaml REPL, like `iex -S mix` or `rails console`. Evaluate against the live runtime with the app's own modules in scope:";
      "";
      "```sh";
      "fennec console                 # standalone REPL (no HTTP server)";
      "fennec console --eval 'Task.count []'   # one phrase: its result, exit 1 on a mistake";
      "fennec console < script.ml     # phrase by phrase, each ends with ;;, up to the first mistake (told with its line)";
      "fennec dev --console           # the dev loop AND a REPL pinned to the bottom of the feed";
      "```";
      "";
      "The backend is shared on disk, so what you query is the same data the dev server serves. Ctrl-C cancels a running eval; Ctrl-D leaves. Use it to probe collections, call a workflow, or check an Accounts/Sift expression without writing a throwaway test.";
      "";
      "## Business Logic";
      "";
      "`workflows/` is the server's alone: `let[@workflow] place_order email slug = …` (parameters as any function's) runs in ONE transaction — every write commits on return or none on raise; concurrent callers are serialized; a nested workflow joins the outer one. Call it like a function from a page, a method or another workflow. Hang effects off it: `let[@after place_order] confirm (o : Order.t) = …` runs after commit (a mail sent there is delivered exactly once), `let[@cron \"0 7 * * 1\"] digest () = …` / `let[@every 60.] sweep () = …` are schedules; one of all servers runs each, and a deploy that breaks a job off leaves it to the next server. `let[@always] follow_the_mailbox () = …` is a loop that one server always runs: a queue, an open connection. An effect of your own that escapes the system (a webhook POST, an analytics write kept off the response) is typed and owed through the same outbox: `let hook = Pulse.Outbox.define \"webhook\" Delivery.codec (fun ~id d -> …)` once, `Pulse.Outbox.send hook d` anywhere (at least once, `id` the idempotency key; one that raises is tried again, for three days; `~at_once:8` lets several go beside each other; examples/api's click + webhooks). Another service is called with `Paw.Client.request ~net:(Fennec.net ()) ~meth:\"POST\" ~headers ~body url` (its answer: `status`, `headers`, `body`; it raises when nobody answers), and with `~public:true` where a user has written the URL: then it reaches nothing in the server's own network. They register on their own: even a `[@cron]` that nothing calls runs. Pure rules test inline with `let%test`; the full flows as an Eio test under `test/` (examples/shop is the reference: a checkout race that never oversells).";
      "";
      "**Stored data changes with its type.** When a field is renamed, gets another meaning or has to be there from now on, write `migrations/prices_in_cents.ml`: `let%migration \"2026-12-26\" = Fennec.Migration.each \"products\" in_cents`, where `in_cents row` gives the changes of one stored document, `Fennec.Migration.[ set [ (\"price\", Bson.int 900) ]; unset [ \"euros\" ] ]`, or `[]`. It is a plain function, so its `let%test` stands beside it. A migration runs once in each database, before the first request, in one transaction; one that fails names the row and leaves everything as it was. `let%migration[@background]` for more than some 100,000 rows, `[@by_hand]` for a repair (`./server run prices_in_cents --dry`). Never edit one that has run somewhere: write the next. `let%ensure \"the plans\" = …` saves data that belongs to the code, at each start.";
      "";
      "**Demo data** is `let seed () = …` in a file of `seed/`: it fills an empty database of development and of each test, once, and calls your workflows. Nothing else can name it, and a release is without it. After a change of it, `fennec clean --db`.";
      "";
      "**Settings of an installation** (keys, addresses, limits) are declared at the top of the file that uses them, mostly in `services/`: `let key = Fennec.secret \"STRIPE_KEY\"`, then `key ()`. `Fennec.setting ~default:\"DE\" \"SHOP_COUNTRY\"`, `Fennec.setting_as int_of_string_opt \"FREE_SEATS\"`, `Fennec.setting_opt \"SEARCH_URL\"`; `~dev` is the value of development and tests. Never `Sys.getenv`: what is declared stops a production server at the start when it is missing, and `./server settings` lists it. The keys of your own machine stand in `.env` beside `server.ml` (`NAME=value`; not in git, never read by tests or a release), and `fennec dev` hands a change on at once.";
      "";
      "## Auth";
      "";
      "Refusals are shared by every layer — Meteor's `throw new Meteor.Error(…)`, typed: `Fennec.not_found ()` (the record isn't there — or isn't there FOR THIS CALLER: hidden reads as absent, never a 403 that confirms it exists), `Fennec.forbidden \"why\"` (the caller may not), and `Fennec.invalid ~field:\"name\" \"Give the den a name\"` (the input can't be taken as given; `~field` optional). `Fennec.refuse ~status:410 \"Deleted\"` is for every other status. Raise them from the workflow that checks the rule and every caller answers alike: a page is the app's `not_found.mlx` or `error.mlx` in its layout, an address for machines says it in JSON, a method a \"404\"/\"403\"/\"422\" error carrying the reason, a form's `submit` the form again with the reason beside `field` (or above the form). A live publication sends nothing for a `not_found`, as if there were nothing; any other refusal, and a failure, leaves the subscription not ready, and `Pulse.refused ()` has its name and the reason. Inside a method file, `Pulse.invalid` / `Pulse.forbidden` are the same refusals. Never declare an app's own Invalid/Hidden/Denied exceptions, wrap methods in a guard that maps them, or catch them page by page. Signing in is one call in the `submit` of the app's own `login.mlx` (`let access = opened public`): `let submit () (t : t) = redirect (Accounts.sign_in ~login:t.login ~password:t.password ())` — username or email, throttled, on to where the visitor was going, and a miss shows the form again (`Form.error f \"\"` is its place). Signing out is `let%action sign_out () = Accounts.sign_out (); redirect \"/login\"` behind a button. Who may open what is `let access` in the layout, page or address (see Pages and Addresses), never a paw over paths in `server.ml`. A `<form method=\"post\">` in a `.mlx` carries its CSRF token by itself. Who is asking, anywhere on the server (page, method, publication; an address in a `.ml` passes `~conn`): `Accounts.me ()` (an option), `Accounts.signed_in ()` where there must be one (the id, never a \"\" sentinel; an anonymous caller is refused \"Sign in first\", a 403), `Accounts.allowed ?scope perm` / `Accounts.in_role role` for the caller, `Accounts.permits ?scope uid perm` for anyone (plain bools). A route that is mounted by hand is guarded by hand, with `Accounts.require_user ()` / `require_role` / `require_permission` (per route: `Paw.get \"/admin\" (Paw.seq [ Accounts.require_role Accounts.Roles.Role.admin (); handler ])`). Before everything at once, `Fennec.serve ~guard:(fun ~changes what -> …)` is asked: a server that only shows, a site that is closed for now. Provision a user on the box with the server binary itself: `echo \"$PW\" | ./server accounts create alice --role admin` (also `grant` / `revoke`). Never create or promote users from an HTTP route, and never call `Mirage_crypto_rng_unix.use_default` — `Fennec.serve` seeds the RNG.";
      "";
      "## Mail";
      "";
      "A mail is a file of `web/emails/`: `order_shipped.mlx` has `let subject (o : Order.t) = \"Order \" ^ o.number ^ \" is on its way\"` and `let view (o : Order.t) = <div>…</div>` with the same arguments, `[%%style]` if it wants, and a link like any other, `href={Paths.Shop.orders_id ~id:o.id}`. `Order_shipped.send_to (Fennec.Mail.Address.v ~name:o.name o.email) o` sends it (`?cc ?bcc ?reply_to ?attachments`), and `mail_to` only makes it, for a test. By itself it has a text beside the HTML, its styles in each element, and the host in front of its links. `web/emails/layout.mlx` says for all of them `let from = \"The Shop <orders@shop.example>\"` and what stands around them, `let view = <main>{outlet ()}</main>`; `let endpoint = \"admin\"` there or in a mail is where its links lead, if not to the first endpoint. Send from an `[@after]` reaction: then the mail is in the outbox with the commit it tells of, and is tried again for three days while the mail server is away. Those about an account (verify, new password, sign-in link) are there: `mail = Some (Accounts.Mailer.default ~from:Layout.from ())`, each replaced by one of yours with `{ … with verify_email = (fun to_ ~url -> Please_verify.mail_to to_ ~url) }`. `MAIL_URL` (`smtp://`, `smtps://`) is the mail server, `FENNEC_URL` / `FENNEC_URL_<NAME>` the address in production behind a proxy. What was written by hand goes with `Fennec.Mail.send (Mail.make ~from ~to_ ~subject ~text ?html ())`. In dev every DELIVERED mail lands in the built-in mailbox at `/_fennec/mailbox` on each endpoint (live, HTML sandboxed, `.eml` download) — nothing to wire. It is also the test oracle: `eventually (fun () -> get \"/_fennec/mailbox/messages.json\" ~expect:[ body_contains \"we've got it\" ])` (each `fennec test` instance has its own box).";
      "";
      "## Deploy";
      "";
      "`fennec release` produces the deployable: it discovers the server, builds it native under the `release` profile (inline tests stripped; a web app's JS/CSS/static web root baked into the binary), verifies the binary is prod-lean and that its web root actually embedded, starts it once and asks for every page that needs nothing in its address (so one that raises only in production stops the release, and says why), strips it, and stages a single self-contained binary into `./dist` — then prints the runtime deploy contract. An app with collections or a login does not start in production until `MONGO_URL` says where the data is, `burrow:///var/lib/shop` or `mongodb://…`; an image has the volume `/data` for it and a user without rights. What was built takes words, too: `./server settings` (what it reads, and what is missing), `./server check` (the same trial as in the release, on an empty database in memory), `./server migrate`, `./server run <migration>`, `./server accounts create ada --role admin`, `./server --help`.";
      "";
      "```sh";
      "fennec release                 # build, verify, strip, stage ./dist/<server>";
      "fennec release --check         # verify only (CI gate); stage nothing";
      "fennec release --docker        # also emit a runtime Dockerfile";
      "fennec release --target linux/amd64   # for a server: built in Docker -> ./dist/linux-amd64/<server>";
      "```";
      "";
      "Plain `dune build --profile release` produces the same artifact; `fennec release` adds the incantation, the two silent-failure checks, and the run-time contract. What a release has built is in production wherever it lies, so there is NO mode flag to set. Run it with a `MONGO_URL` (`burrow:///abs/path/db` for embedded-durable, `mongodb://…` for hosted; a missing URL fails clearly rather than silently running in memory); `FENNEC_ENV=development` tries it as if it were still being worked on. It listens at every address of the machine or container, IPv4 and IPv6, on `FENNEC_PORT` (else `PORT`, else 80, or 443 with a certificate), and its first line says where; behind a proxy on the same machine set `FENNEC_HOST=127.0.0.1`. HTTPS needs no proxy: `Fennec.serve ~acme:(Acme.auto ())` orders certificates of Let's Encrypt for the `~hosts` of the endpoints and renews them while it runs; the names have to lead to the machine at the ports 80 and 443, and the folder `FENNEC_ACME_DIR` has to outlive the server (in a container it is a volume). In development nothing is ordered. The dev loop listens for this machine only; `FENNEC_HOST=0.0.0.0 fennec dev` lets a phone in the same network try the app.";
      "";
      "`--target linux/amd64` (or `linux/arm64`) builds the app with `fennec release` in a container of that platform, into `./dist/<os-arch>/`, or with `--image TAG` into an image with nothing but the program in it. The first time compiles the packages and takes minutes; Docker keeps them. `--build-image` names an image that has them already.";
      "";
      "Each release writes `.fennec/collections.txt`, what the collections hold: commit it. The next release compares with it and names the rows that one of both versions could not read. A new field that has to be there needs a `[@default …]` or a migration; a field that is renamed or dropped goes in two releases, first reading both.";
      "";
      "## Agent Fastlane";
      "";
      "Do not run `dune build` or `dune test` after an edit, and start nothing: with the hook installed the dev server tells what each edit came to. Once on a machine:";
      "";
      "```sh";
      "fennec agent attach      # into every coding harness that is there; `fennec agent detach` removes it";
      "```";
      "";
      "Where no `fennec dev` runs, the first edit of an app starts one in the background, and it ends when nobody has needed it for an hour. It tells with its first verdict where the app runs. `fennec dev --stop` ends it for good. What the hook runs is:";
      "";
      "```sh";
      "fennec agent hook --timeout 12";
      "```";
      "";
      "After attach, edit application files normally. The first edit that reaches the hook injects model context containing `Fennec dev feedback after this tool`. Do not compensate by tailing logs or running build/test probes after every application edit.";
      "";
      "The hook answers with what this session's own saves came to, as soon as that is known, and is silent at once if nothing is built from them: silence after an edit means that there is nothing to look at. Do not call separate wait commands after edits. Do not parse terminal output.";
      "";
      "The agent verdict includes served change, inline-test result when tests ran, inferred affected surface, timing fields, and focused compiler diagnostics with file/line/code frame when a build fails.";
      "";
      "Runtime HTTP errors (any 5xx, or a request that fell through the error funnel) are tracked separately from build/test verdicts. New ones since your last tool are appended to the same post-tool feedback (`N runtime HTTP error(s) since your last check`), so you see async failures without polling. The full session list:";
      "";
      "```sh";
      "fennec agent errors            # status · method · path · timing · message, one row per failure";
      "fennec agent errors --after ID # only failures newer than ID";
      "```";
      "";
      "Recovery:";
      "";
      "```sh";
      "fennec agent status";
      "```";
      "";
      "`status` reports the journal, latest verdict, configured port, and whether the recorded devserver pid is alive.";
      "";
      "Framework and monorepo development is different: do not attach fastlane while editing Fennec itself. Use focused `dune build` / `dune runtest` checks for the package or module you changed.";
      "";
      "## Tests";
      "";
      "```sh";
      "fennec test              # unit";
      "fennec test http";
      "fennec test browser";
      "fennec test system";
      "fennec test docs --strict";
      "fennec test new system NAME";
      "```";
      "";
      "Use the narrowest cut that proves the change. `all` is the full local confidence pass.";
      "";
      "Inline `let%test` are unit caliber: each must finish within 50 ms of its own time (`HUNT_BUDGET_MS`). A test that is slow on purpose names its reason: `let%test \"… [budget 300ms: real corpus]\"`. What only tests use goes into `let%fixture`. What costs money or reaches somebody else has a stand-in in a test: `if Fennec.is_test () then sample else ask_the_model ()`, which also holds for the app while `fennec test http` looks at it. They stand right behind what they test, also in code that runs in the browser: a release has none of them. Output is failures + one summary line; `HUNT_VERBOSE=1` lists every test.";
      "";
      "What needs a database (workflows, reactions, the scheduler, methods) is a plain executable in `test/core/`, the one folder with a `dune` of its own (`(tests (names …) (libraries app fennec.testing))`): `Fennec_testing.run @@ fun () -> …` boots it like `Fennec.serve` on a fresh embedded store that is removed afterwards (`FENNEC_TEST_DB=:memory:` for memory), captures mail (`mails_to \"a@b.example\"`), and gives `check`, `forbidden f`, `missing f`, `invalid f`, `refusal f` (the reason: `refusal (fun () -> Packs.found uid \"  \" \"x\") = Some \"Give the pack a name\"`) a typed `call ~user Save_article.save_article draft`, and `scans f` (the queries `f` made that had no index: `scans (fun () -> Book.agenda rumi) = []`). In an http cut, `submit page fields` posts the page's form the way a browser does (CSRF token included); a bare `post ~form` is a forged request. `module E2e = Fennec_e2e.Make (Hunt)` (library `fennec.e2e`) gives an http cut `published \"book.dens\"` (what a publication sends whoever is signed in, so who may see what is tested from the outside) and `called \"method.name\" ~params`, gives a browser cut `hydrated` and a system cut `dev sb` (this app's `fennec dev` on a database of its own) and `console sb phrase`. An http, browser or system cut also has `contains`, `count_of`, `all_after body {|href=\"|}` and `url_encode`.";
      "";
      "## Agent Rules";
      "";
      "- Before using unfamiliar Fennec APIs, run `fennec discover \"TASK\"`; do not guess from training data.";
      "- Edit, and read what the hook says. If nothing has ever come after an edit of an app, run `fennec agent attach` once and start a new session.";
      "- When editing the Fennec framework or monorepo itself, do not attach fastlane; use focused Dune checks.";
      "- Trust hook verdicts for compile/test/reload feedback; they are generated by the devserver, not by terminal scraping.";
      "- Treat attach as live after an edit produces `Fennec dev feedback after this tool` in your model context.";
      "- On build failure, fix the reported focused diagnostic first.";
      "- Do not run explicit wait commands as the normal loop; use `fennec agent status` only for recovery.";
      "- Avoid adding local harness config or root instruction files unless the user explicitly asks.";
      "- Before final handoff, run the relevant `fennec test ...` cut or explain why it was not run.";
      "" ]

let%test "the guide knows nothing of a layout that is no more" =
  let guide = render () in
  not (List.exists (Hunt_unit.contains guide) [ "web/handlers"; "main.mlx"; "fennec add"; "Doc.scripts"; "Paw.form"; "mirror"; "-handler-" ])

let%test "guide names the agent hook" =
  Hunt_unit.contains (render ()) "fennec agent hook --timeout 12"

let%test "guide names attach path" =
  Hunt_unit.contains (render ()) "fennec agent attach"

let%test "guide teaches pre-edit discovery" =
  Hunt_unit.contains (render ()) "fennec discover \"TASK\""
  && Hunt_unit.contains (render ()) "## Before Editing"

let%test "guide tells agents not to guess unknown apis" =
  Hunt_unit.contains (render ()) "do not guess from training data"

let%test "guide tells agents not to poll builds after hooks" =
  Hunt_unit.contains (render ()) "Do not run `dune build` or `dune test` after an edit"

let%test "guide teaches the live-data loop (collection, publication, optimistic method)" =
  let g = render () in
  List.for_all (fun n -> Hunt_unit.contains g n)
    [ "## Live Data"; "[@@deriving collection"; "web/publications/"; ".live ~room"; "let visible me"; "let optimistic"; "Send_message.call" ]

let%test "guide teaches test budgets + fixtures" =
  let g = render () in
  Hunt_unit.contains g "[budget 300ms:" && Hunt_unit.contains g "let%fixture"

let%test "guide excludes framework work from fastlane" =
  Hunt_unit.contains (render ()) "do not attach fastlane while editing Fennec itself"
  && Hunt_unit.contains (render ()) "use focused Dune checks"

let%test "guide makes hook the only normal fastlane path" =
  Hunt_unit.contains (render ()) "Fennec dev feedback after this tool"
  && Hunt_unit.contains (render ()) "Do not run explicit wait commands"
  && not (Hunt_unit.contains (render ()) "fennec agent wait --after")

(* ── human rendering ───────────────────────────────────────────────────────────────────────────
   The SAME guide markdown, pretty-printed for a person at a terminal: brand-orange headers, cyan
   commands, dimmed inline comments, no raw `#`/```/backtick noise. [render] stays the canonical
   markdown an agent consumes ([fennec skill]); [render_human] is what bare [fennec] prints — and it
   degrades to the raw markdown the moment colour is off (piped, NO_COLOR, not a TTY), so a redirect
   never gets escape soup. One source of truth; two faithful renderings. *)

(* recolour `inline code` spans in prose: drop the backticks, tint the inner text *)
let tint_inline tint s =
  let b = Buffer.create (String.length s) and n = String.length s and i = ref 0 in
  while !i < n do
    if s.[!i] = '`' then (
      match String.index_from_opt s (!i + 1) '`' with
      | Some j -> Buffer.add_string b (tint (String.sub s (!i + 1) (j - !i - 1))); i := j + 1
      | None -> Buffer.add_char b '`'; incr i)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

let pretty (t : Tty.t) (md : string) : string =
  let bold s = Tty.sgr t "1" s and dim s = Tty.sgr t "2" s in
  let brand s = Tty.sgr t "38;5;173" s (* warm terracotta, the Fennec brand *) and cyan s = Tty.sgr t "36" s in
  let has p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p in
  let drop n s = String.sub s n (String.length s - n) in
  (* a code line "cmd        # note" → command tinted, the aligned trailing comment dimmed; indent 2 *)
  let code_line line =
    let n = String.length line in
    let rec hash i = if i >= n then None else if line.[i] = '#' && i > 0 && line.[i - 1] = ' ' then Some i else hash (i + 1) in
    match hash 0 with
    | Some k -> "  " ^ cyan (String.sub line 0 k) ^ dim (drop k line)
    | None -> "  " ^ cyan line
  in
  let in_code = ref false in
  String.split_on_char '\n' md
  |> List.filter_map (fun line ->
         if has "```" (String.trim line) then (in_code := not !in_code; None) (* drop fence markers *)
         else if !in_code then Some (code_line line)
         else if has "## " line then Some (brand "▌ " ^ bold (brand (drop 3 line)))
         else if has "# " line then Some (bold (brand (drop 2 line)))
         else if has "- " line then Some ("  " ^ brand "•" ^ " " ^ tint_inline cyan (drop 2 line))
         else Some (tint_inline cyan line))
  |> String.concat "\n"

let%test "pretty render tints headers + strips markdown noise, keeps the content" =
  let t = { Tty.plain with color = true; interactive = true } in
  let p = pretty t (render ()) in
  Hunt_unit.contains p "\027[" (* emitted ANSI *)
  && Hunt_unit.contains p "Fennec"
  && Hunt_unit.contains p "fennec discover"
  && not (Hunt_unit.contains p "```")  (* fence markers gone *)
  && not (Hunt_unit.contains p "## ")   (* header hashes gone *)

(* bare [fennec]: pretty when a person is watching a colour terminal, raw markdown otherwise *)
let render_human () =
  let t = Tty.detect () in
  if t.color then pretty t (render ()) else render ()

let%test "human render is the raw guide when colour is off (pipes/agents/tests)" =
  render_human () = render ()
