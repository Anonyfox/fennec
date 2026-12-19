(** Attribution of a verdict's findings to the editing sessions that introduced them — kept by the
    dev supervisor (the journal's one writer), fed by the sessions' pre-edit marks. A known finding
    keeps its owners; a new one goes to the sessions that wrote its file since the last verdict, else
    to every session that wrote anything, else to no one (an unclaimed edit: every session sees it). *)

type t

(** A ledger over [dir]'s writes log; [root] relativizes the marks' absolute paths to dune's. *)
val create : dir:string -> root:string -> t

(** Attribute this verdict's findings ([by] filled in), consuming the writes since the last call. *)
val attribute : t -> Finding.t list -> Finding.t list
