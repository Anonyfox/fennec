(** Sources that dune copied wrongly and will not copy again.

    An edit that lands between dune reading a file's digest and copying the file leaves the new content
    recorded under the old digest. Undo that edit and, for dune, the copy is current: neither a rebuild nor
    a [touch] replaces it, not even deleting the copy (dune 3.23). What is built from it is then in no
    source: a page a dev server shows, or code a release ships. *)

(** [heal ~env ~flags ~root ~context dirs] compares the sources under [dirs] (relative to the workspace [root])
    with their copies in the build context [context]. Those that differ, as they do after any edit made
    while no build ran, are built with [dune build] and the caller's [env] and [flags]. What
    differs even then was recorded wrongly: dune is made to copy it again. Returns the files that this put
    right. Costs a [stat] or two per file. Call it while no dune holds that build dir. *)
val heal : ?env:(string * string) list -> ?flags:string list -> root:string -> context:string -> string list -> string list

(** Whether dune has a copy of this source that says something else. *)
val is_other : root:string -> context:string -> string -> bool

(** What to tell the user about the healed files. *)
val notice : string list -> string
