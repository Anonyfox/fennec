(** [diff ~old_list ~new_list ~added_before ~changed ~moved_before ~removed] emits the
    ordered observeChanges operations that transform [old_list] into [new_list] (both [id→doc] in
    order), using an LCS so only genuinely-moved documents are repositioned. Each callback's
    [before] argument is the id to insert before, or [None] for the end of the list. *)
val diff :
  old_list:(string * Bson.t) list ->
  new_list:(string * Bson.t) list ->
  added_before:(string -> Bson.t -> string option -> unit) ->
  changed:(string -> Bson.t -> string list -> unit) ->
  moved_before:(string -> string option -> unit) ->
  removed:(string -> unit) ->
  unit
