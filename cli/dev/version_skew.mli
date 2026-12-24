(** CLI ↔ library version skew: [fennec dev] / [fennec new] warn (one line, never fatal) when this CLI's
    build identity differs from the installed [fennec] library's — the stale-binary failure that
    surfaces far from its cause. Stands down inside a fennec source workspace, for a CLI of unknown
    identity, or when no installed library is found. *)

(** This CLI's build identity ([git describe --tags --always] at build time, or ["unknown"]). *)
val cli : string

(** The warning for the project at [root], if this CLI and the installed libraries disagree. *)
val check : root:string -> unit -> string option

(** Whether the project at [root] uses fennec at all, by its [dune-project] or a [dune] file in one of [dirs], the folders in it
    that are worked on. [read] gives the text of a file, by default that on the disk. *)
val concerns : ?read:(string -> string option) -> root:string -> dirs:string list -> unit -> bool
