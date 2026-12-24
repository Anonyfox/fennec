(** Attribution of a verdict's findings to the editing sessions that introduced them — kept by the
    dev supervisor (the journal's one writer), fed by the sessions' pre-edit marks. A known finding
    keeps its owners; a new one goes to the sessions that wrote its file since the last verdict, else
    to those that wrote a file it reads, else to every session that wrote anything, else to no one (an
    unclaimed edit: every session sees it). *)

(** Who has introduced what, as far as the verdicts of this supervisor tell. *)
type t

(** A ledger over [dir]'s writes log; [root] relativizes the marks' absolute paths to dune's. *)
val create : dir:string -> root:string -> t

(** The workspace-relative files sessions marked as written since the last {!attribute} — exact where
    dune's trigger line names only the first change of a burst. Doesn't consume them. *)
val pending_files : t -> string list

(** Attribute this verdict's findings ([by] filled in), consuming the writes since the last call.
    [reads file] is every workspace-relative source the file depends on ([[]]: unknown) — the dev
    supervisor passes the module graph dune recorded. *)
val attribute : ?reads:(string -> string list) -> t -> Finding.t list -> Finding.t list
