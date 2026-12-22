(** Sources that dune copied wrongly and will not copy again.

    An edit that lands between dune reading a file's digest and copying the file leaves the new content
    recorded under the old digest. Undo that edit and, for dune, the copy is current: neither a rebuild
    nor a [touch] replaces it (dune 3.23), and the dev server would serve text that is in no source. *)

(** [heal ~build_dir ~context ~build roots] compares the sources under [roots] (relative to the working
    directory) with their copies in [context]. [build files] has dune build those that differ, as they do
    after any edit made while no build ran, and says whether it succeeded. What differs even then is
    returned, and dune's record in [build_dir] is dropped, so that the next build starts from the sources.
    Call it while no dune runs in [build_dir]. *)
val heal : build_dir:string -> context:string -> build:(string list -> bool) -> string list -> string list
