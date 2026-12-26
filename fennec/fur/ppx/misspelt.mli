(** A name that Fennec knows, with a letter wrong. The author would take it for theirs and hear nothing: [let acces = …] guards no page, and
    [let[@wrokflow]] is no transaction. *)

(** A definition of this file that is nearly one of [known], where that one is not there, and that nothing in the file uses.
    @raise Location.Error at the definition *)
val refuse : known:string list -> Ppxlib.structure -> unit

(** An attribute of a definition that is nearly one of Fennec's.
    @raise Location.Error at the attribute *)
val refuse_attributes : Ppxlib.structure -> unit
