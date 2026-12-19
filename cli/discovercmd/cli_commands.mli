(** The [fennec] commands as discover items, read off the CLI's cmdliner tree in its source (the
    snapshot is linked into the binary, so it cannot come from running it). *)

(** [extract ~file ~contents] — every user-facing command defined in [contents] (the text of the CLI's
    main source, [file] its repo-relative path for source refs) as a [Command] item — doc = the one-line
    doc + the man page's prose (+ the flags' docs for a single-command binding), signature = the man
    page's examples — plus those examples as Example evidence. Subcommands of a [Cmd.group] are
    ["fennec <group> <name>"]; internal plumbing ([~docs:"INTERNAL COMMANDS"]), ["__"]-prefixed
    commands and the root are left out. Unparseable text yields none. *)
val extract : file:string -> contents:string -> Discover_model.public_item list * Discover_model.evidence list
