(** [fennec new NAME] — scaffold a full, working, ISOMORPHIC Fennec web app.

    Emits a self-contained dune project (its own [dune-project] carrying the [(dialect (name mlx) …)]
    stanza + the [fennec]/[fennec-cli] deps) with the complete default layout: file-routed SSR pages
    ([web/apps/main]), a shared components library with one client island (the Counter — proving
    hydration), a document shell, the app stylesheet, and the dual-compile plumbing that mirrors [web/]
    for the browser bundle — folded into the root [dune] as a phantom [_client] subdir block (no
    [_client/] source files; outputs materialise under [_build/]). So immediately after:

    {[ cd NAME && dune build && fennec dev ]}

    the app builds, serves real SSR HTML, hydrates the island, and the editor lights up on the [.mlx].
    The dune rules reach the framework codegen through the ONE binary a user has — [%{bin:fennec}
    route-gen] / [style-extract] (and [build] for bundling + [--stage] layout); a standalone project
    has no in-repo tool exes.

    The file SET is pure (so it is unit-tested without touching disk); {!run} writes it. *)

(** Sanitize a user-supplied project name into a valid OCaml library name: lowercase, non-alphanumeric
    runs collapsed to [_], a leading digit prefixed with [_]. ["my-cool-app"] becomes ["my_cool_app"].
    Pure; exposed for testing. *)
val lib_name_of : string -> string

(** The (relative-path, contents) files a scaffold named [name] consists of. Pure and deterministic —
    the unit tests assert the generated [dune-project] carries the dialect stanza and the deps, and
    that [server.ml] + the [.mlx] are present. *)
val files : name:string -> (string * string) list

(** Scaffold a new app named [name] in [in_dir] (default: the cwd). Creates [in_dir/name/…], refusing
    to write into a non-empty existing directory. Prints what it wrote + the next steps. Returns a
    process exit code (0 on success, 1 on a bad name or an occupied target). *)
val run : ?in_dir:string -> string -> int
