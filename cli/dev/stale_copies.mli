(** Sources that dune copied wrongly and will not copy again.

    An edit that lands between dune reading a file's digest and copying the file leaves the new content
    recorded under the old digest. Undo that edit and, for dune, the copy is current: neither a rebuild nor
    a [touch] replaces it, not even deleting the copy (dune 3.23). What is built from it is then in no
    source: a page a dev server shows, or code a release ships. *)

(** [heal ~root ~context ~dune dirs] compares the sources under [dirs] (relative to the workspace [root])
    with their copies in the build context [context]. Those that differ, as they do after any edit made
    while no build ran, are built with the command [dune] ("dune build", with the caller's flags). What
    differs even then was recorded wrongly: dune is made to copy it again. Returns the files that this put
    right. Costs a [stat] or two per file. Call it while no dune holds that build dir. *)
val heal : root:string -> context:string -> dune:string -> string list -> string list

(** What to tell the user about the healed files. *)
val notice : string list -> string
