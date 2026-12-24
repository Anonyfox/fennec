(** The collection write/read seam behind a model's generated [create] / [save] / [delete] / [find_one]
    / [where] / [all] / [count] (the Meteor-style methods on the module). Isomorphic, the sibling of
    {!Ddp_client}: the server installs the real backend at boot ([Fennec_pulse_app]); on the client these
    are stubs — a client changes data through a method, never the collection — that raise if called and
    are dead-code-eliminated when they aren't. *)

(** One one-shot read: filter, order, window. {!where}, {!find_one} and {!all} are this query with
    defaults, so they share the backend's one [read] op. *)
type query = { where : Filter.t list; sort : Sort.t option; skip : int option; limit : int option }

(** The installed backend — one polymorphic op per verb (a first-class-polymorphic record so one
    install covers every collection type). *)
type backend = {
  create : 'a. 'a Def.t -> 'a -> 'a;
  save : 'a. 'a Def.t -> 'a -> 'a;
  delete : 'a. 'a Def.t -> 'a -> unit;
  read : 'a. 'a Def.t -> query -> 'a list;
  count : 'a. 'a Def.t -> Filter.t list -> int;
}

(** [install b] makes [b] the live backend (server boot). *)
val install : backend -> unit

(** Insert a value through the installed backend; returns it with its new [id]. *)
val create : 'a Def.t -> 'a -> 'a

(** Replace the stored document that has the value's [id]; returns the saved value. *)
val save : 'a Def.t -> 'a -> 'a

(** Remove the document that has the value's [id]. *)
val delete : 'a Def.t -> 'a -> unit

(** [where def ?sort ?skip ?limit sel] — the matching aggregates, ordered and windowed in the engine
    (an index serves the sort; nothing is loaded to be dropped). *)
val where : 'a Def.t -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> Filter.t list -> 'a list

(** [find_one def ?sort sel] — the first match ([limit 1] in the engine), or [None]. *)
val find_one : 'a Def.t -> ?sort:Sort.t -> Filter.t list -> 'a option

(** [all def ?sort ?skip ?limit ()] — every aggregate, ordered and windowed. *)
val all : 'a Def.t -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'a list

(** The number of documents matching the filters, also of those that do not fit the model and that the reads skip. *)
val count : 'a Def.t -> Filter.t list -> int

(** The ambient sim for a method's optimistic slot. [with_sim w f] runs [f] (the slot body) with [w]
    bound as the current sim, so the model write verbs called inside predict against the local cache;
    the browser backend reads it via [current_sim]. Restored on exit. *)
val with_sim : Method.sim_writes -> (unit -> 'a) -> 'a

(** The sim bound by the innermost enclosing {!with_sim}, if any. *)
val current_sim : unit -> Method.sim_writes option
