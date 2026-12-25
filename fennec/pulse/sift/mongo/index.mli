(** Declarative indexes over field handles — declared once with the model, reconciled at boot
    ({!declare} + the runtime's [ensure_indexes]). A renamed field is a compile error here too.
    The NAME encodes the spec under an [fx_] prefix so reconcile is name-based and only
    fennec-managed indexes are ever auto-dropped.

    {[ let () = [%index unique email; team; desc created; unique (team, slug); columns (team, role, seats) ]   (* the [%index] DSL *)
       let () = Def.index collection Index.[ unique (asc Fields.email) ]                                       (* explicit form *) ]}
*)

(** One declared index. *)
type t

(** Ascending / descending single-key index. *)
val asc : _ Sift.field -> t

(** A descending single-key index. *)
val desc : _ Sift.field -> t

(** A compound index from several single keys ([compound [ asc a; desc b ]]). *)
val compound : t list -> t

(** Mark unique: no two documents have the same value there, in every database, the one in memory too. An option that is
    [None] and an empty list are no value: there may be any number of documents without one. *)
val unique : t -> t

(** An index of columns: these fields of all documents, side by side. It finds no document, but a count, a sum and a group
    that ask for nothing else are answered out of it without reading the documents. Which way each of them is given makes no
    difference. Burrow has such an index; on a MongoDB there is none, and the answers are the same.

    {[ let () = Def.index collection Index.[ columns [ asc Fields.source; asc Fields.at; asc Fields.ms ] ] ]} *)
val columns : t list -> t

(** Register a collection's indexes by name (used by {!Def.index}; the runtime reconciles them at
    boot), beside those that were registered before. Prefer {!Def.index} which supplies the name. *)
val register : string -> t list -> unit

(** The declared indexes for a collection name (the runtime's reconcile reads this). *)
val for_collection : string -> t list

(** The deterministic fennec index name (encodes fields+directions+unique). *)
val name : t -> string

(** Whether a backend index name is fennec-managed (safe to auto-drop when undeclared). *)
val is_fennec_name : string -> bool

(** [taken_in indexes refusal] — the field whose value another document has already, going by what the database says of it, which
    names the index: of several fields the last, as the slug of [unique (team, slug)]. [None] if it is none of these. *)
val taken_in : t list -> string -> string option

(** Whether the index enforces uniqueness. *)
val is_unique : t -> bool

(** The documents that a unique index speaks of, if not of all: those with a value in each field that may be without one. *)
val partial : t -> Bson.t option

(** The Mongo key spec ([{ field: 1|-1, … }]). *)
val keys_bson : t -> Bson.t

(** What else belongs to it: of {!columns} which they are. *)
val options : t -> (string * Bson.t) list
