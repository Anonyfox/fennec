# How an app is built and run

An app is a plain dune project. dune builds it, the program `fennec` makes what dune cannot, and the server knows neither of them. This page says who
does what, what they tell each other, and why it is like that.

## Who does what

| | Where | |
| --- | --- | --- |
| **dune** | | Owns the build: what it makes is the app, and it has the last word. |
| **`fennec`** | `cli/` | Is called by dune's rules for what is made of an app's files, scripts, styles and pictures. Runs dune and the server for whoever works on the app: `dev`, `test`, `console`, `release`. |
| **`fur`** | [a repository of its own](https://github.com/fennec-ml/fur) | Reads a `.mlx`, for dune and for the editor. It runs for each file, so it is small and starts in milliseconds. |
| **the framework** | `fennec/` | Runs in the server and in the browser. It watches nothing. |
| **the app** | `examples/…` | Its files, each in the folder that says what it is, and one line in its `dune`. |

**Whatever dune can build, it builds, and `fennec dev` is faster at the same.** dune looks at the whole project before it does anything, and links whole programs: in an app of a thousand modules that is a second
and more for one changed line. So `fennec dev` watches the files itself, starts the compiler with the commands that dune has for them (`dune rules`), and runs what comes of it. When nobody waits any more dune builds,
each file is compared, and dune's counts. That both make the same is tested with random saves (`test/scale/same.exe`).

Without `fennec dev` the project builds and runs: `dune build` and `dune exec ./server.exe`.

## What dune is told

An app's `dune` says which packages it uses and includes `.fennec/app.dune`. That file is the same in every app and is written by `fennec`
(`cli/dev/app_dune.ml`), so nobody maintains rules, and a new version of Fennec brings its own.

- **One text, two programs.** The same files are compiled in two of dune's contexts, `default` for the server and `browser` for the pages. The ppx
  takes out of the second one what is only the server's: `load`, `submit`, the body of a method. So nothing is copied, and a mistake is told once, in the
  file that has it.
- **What comes from the names of the files.** Routes, `Paths`, the frames of layouts and the list of bundles are made by `fennec app-files` from the
  tree and the first lines of pages and layouts (`fennec/layout/`). dune cannot make a rule out of what another rule has made in the same folder, so the
  list of bundles is made in `_web/made` and read in `_web/run`.
- **A component waits for nothing that is made of the whole app.** These steps run with every edit. What each compilation needs, the side and its flags,
  is in files that never change; only pages read `fennec.facts`. When the two were one file, an edit in a shop took 100 ms longer.
- **The dev loop links bytecode**, without debug information, and a library by itself for the browser. Native code is made for tests and for a release.
- **The files are in the server only in a release.** Otherwise each change of a style would link the server anew.

## The build folders

One module knows them: `Fennec_dev.Build_dir`.

| Profile | Who uses it | Folder |
| --- | --- | --- |
| `dev` | `dune build`, `fennec test` | `_build/default` |
| `fastdev` | `fennec dev` | `_build/fastdev.noindex` |
| `release` | `fennec release` | `_build/release.noindex` |

Each has its own folder, so none throws away what another has built, and `fennec test` runs while `fennec dev` does: dune locks a folder, not a project.
The ending keeps Spotlight from reading every file that is written there. dune wants such a folder as an absolute path.

Whoever asks dune about the project (`dune describe`) does so in a further one. In the folder of the loop it would wait for a build.

## What the server is told

All of it is in `Fennec_host.Dev_proto`, which both sides use.

- **By its environment**: the port and the address, whether this is development, the process that has started it (it ends when that one is gone), the
  sockets that stay open from one server to the next, and where to listen for news of the build.
- **By a socket, while it runs**: one line, `css` or `reload`, which it hands to the open pages.
- **It answers on stderr**: its addresses, each request, and a port that somebody else has.

**Development or production** is no setting. A release says that it is one, from inside (`Paw.Setting.released`), so it is in production wherever it lies.
`FENNEC_ENV` can say otherwise, and another word in it than the two stops the server.

**Ports.** An endpoint has a name and hosts, and no port. In production there is one port, and the host decides. In development it is the same at the first
port of a block, 4000 without another word, and each endpoint has one of its own behind it, for a browser that knows no hosts. `--port` moves
the block, so two copies of a project run side by side.

## An edit

1. dune sees the file, builds, and says so.
2. Has the server changed, it is started again. The page notices that its socket is gone, and loads anew when there is a server.
3. Has only a style changed, the page gets it without loading. With a script it loads anew. `fennec` compares the contents, since dune writes files anew that
   are the same.
4. The tests that stand in the code run in a process that has the framework loaded already, and forks for each run.
5. Whoever made the edit gets the verdict, an agent inside of the edit itself: [AGENT-FASTLANE.md](AGENT-FASTLANE.md).

The script for this is put into the answer while it is sent, and no file is changed for it.

## Tests

`dune runtest` runs what needs nothing but the code. `fennec test http`, `browser` and `system` start the app for it, each file with an instance, a port
and a database of its own. They are no tests for dune, so that a `dune runtest` never wants a browser.

## Data in development

| | Where | Goes with |
| --- | --- | --- |
| what is built | `_build/` | `fennec clean` |
| the database of `fennec dev` | `.fennec/db/<port>`, or `MONGO_URL` | `fennec clean --db`, which asks first |
| those of tests | in memory, or in a folder for one run | the run |

No two of them share code that makes a path, so that cleaning one never hits another.

A database that another version of Burrow has written is not opened and stays as it is. The server says which folder it is and what can be done.
