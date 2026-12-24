(** The app's module dependency graph, as dune last computed it — the "recorded reads" of every
    source file. dune leaves one [.d] file per module (its ocamldep output: the module names the
    source references) under each [.objs]/[.eobjs] dir; reading those costs a few milliseconds and no
    extra compilation. Names resolve to the scanned sources: a module of the same library or
    executable first, then a top-level name (an unwrapped module, or a wrapped library's name, which
    stands for all of its modules). Names outside the scan (the stdlib, the framework, opam) are
    dropped: the graph answers only about the app's own files.

    The ownership ledger uses {!reads} to give a new error to the session whose edit it depends on;
    {!Affected} uses {!dependents} to name the pages an edit reaches. *)

(** Which files of the app read which. *)
type t

(** [load ~context ~roots] scans [<context>/<root>] for each root (the whole context for [[]]).
    Missing dirs are skipped; a graph with nothing scanned answers [[]] everywhere. *)
val load : context:string -> roots:string list -> t

(** [of_d_files [(objs_dir, d_basename, contents); …]] — the same graph from in-memory [.d] files
    (test seam; [objs_dir] is the [.objs] dir's workspace-relative path). *)
val of_d_files : (string * string * string) list -> t

(** Every workspace-relative source the file's module transitively reads, itself included ([.ml],
    [.mli], [.mlx] alike); [[]] for a file the graph doesn't know. *)
val reads : t -> string -> string list

(** Every source whose module transitively reads the file's module, itself excluded. *)
val dependents : t -> string -> string list
