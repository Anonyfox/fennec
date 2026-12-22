(** The gap in which a build rewrites the web root.

    dune replaces the assembled directory as a whole: it deletes the files, runs the rule, puts the new
    ones in place. For some tens of milliseconds a bundle that exists before and after does not exist, and
    the server already answers, because it restarts as soon as its own binary is linked. A page loaded in
    that moment would get a 404 for its script and never hydrate. *)

(** [await ~sleep ~root path] returns once the file the URL [path] names under [root] exists, or once it is
    clear that no build is about to put it there: its directory has been still for {!quiet} seconds. A file
    being written is waited for too, until its last change is {!written} seconds old. A path
    that names no file (no extension: a page) is never waited for. *)
val await : sleep:(float -> unit) -> root:string -> string -> unit

(** How long a directory must have been unchanged for a missing file to be really missing. *)
val quiet : float

(** How long a file must have been unchanged to be whole. *)
val written : float
