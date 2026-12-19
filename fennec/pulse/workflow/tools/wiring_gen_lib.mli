(** The workflow WIRING MANIFEST. A [[@cron]] / [[@every]] / [[@after]] annotation registers its job or
    reaction at its module's init — but a module is only linked (so only inits) when something references
    it, so a pure-cron workflow nothing calls would silently never run. The manifest references every
    workflow module; the server references ONE symbol ([Wiring.link ()]) to force-link them all. *)

(** [modules dir] — the module names of every source [.ml]/[.mlx] under [dir], nested folders included
    (a workflows lib is [include_subdirs unqualified], so a nested file is still a flat module), sorted,
    without [wiring] itself, build artifacts ([x.pp.ml]) or [_]/[.]-prefixed directories. *)
val modules : string -> string list

(** [manifest mods] — the generated [wiring.ml] source referencing each of [mods]. *)
val manifest : string list -> string

(** [run ~src ~out] — scan [src], write the manifest to [out]. *)
val run : src:string -> out:string -> unit
