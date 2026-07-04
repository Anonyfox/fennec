(** [fennec gen app NAME] — add a second (or third…) page-app to an existing Fennec project.

    A page-app compiles a SECOND time for the browser (its own hydrated bundle), and that per-app client
    mirror needs its own dune library — which dune cannot generate at build time (it forbids [(subdir …)]
    inside a [dynamic_include]). So a real mirror [dune] file is required, and adding an app is the ONE
    structural step that is not just drop-a-file.

    This command is deliberately CREATE-ONLY: it writes new files and NEVER edits your [dune] or
    [server.ml], so it cannot corrupt an existing project. It creates [web/apps/<name>/] (a minimal
    working app), [web/documents/<name>_shell.mlx] (its own document shell — pointing at THIS app's
    bundle, so a second app never loads the first's JS/CSS), and [_client/apps/<name>_client/dune] (its
    browser-bundle mirror, coexisting with the root dune's phantom [_client] block), then PRINTS the two
    edits that mount it — the one thing it can't decide for you (a subpath, or the app's own host).

    The file SET is pure (unit-tested without disk); {!run} writes it. *)

(** The (relative-path, contents) files [fennec gen app NAME] emits, for the app named [app] (already
    sanitized via {!Scaffold.lib_name_of}). Pure and deterministic. *)
val files : app:string -> (string * string) list

(** Create the app named [name] under [in_dir] (default: the cwd, which must be a Fennec project root:
    it has [dune-project] and [web/apps/]). Refuses a name collision and never clobbers. Prints what it
    wrote + the mount snippet. Returns a process exit code (0 on success, 1 on a bad name, a target that
    is not a project root, or an occupied app/mirror directory). *)
val run : ?in_dir:string -> string -> int
