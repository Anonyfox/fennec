(** The network and the clock of the program that runs, for code that nobody hands them to: a method, a workflow, a job. *)

(** Whoever starts the program says what they are. *)
val are : [> [ `Generic | `Unix ] Eio.Net.ty ] Eio.Resource.t -> _ Eio.Time.clock -> unit

(** Each raises [Failure] with a sentence for whoever calls [Fennec.net], [Fennec.clock] or [Fennec.sleep] before that. *)

val net : unit -> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t

val clock : unit -> float Eio.Time.clock_ty Eio.Resource.t
val sleep : float -> unit
