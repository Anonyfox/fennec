(** {!Burrow_sift.Typed} over the reactive engine [R]: values are checked on the way in and read on the way out, and whoever listens hears of each write.

    {[ module T = Fennec_pulse.Typed.Make (R)
       let tasks = T.attach Task.collection backend
       let id = T.insert tasks { id = ""; title; done_ = false }
       let open_ = T.find tasks ~where:Filter.[ eq Task.Fields.done_ false ] () ]} *)
module Make (R : Reactive.REACTIVE) : sig
  module Store : Burrow_sift.Typed.Store with type collection = R.Collection.t
  include module type of Burrow_sift.Typed.Make (Store)

  val attach : 'a Def.t -> R.backend_collection -> 'a t
  (** With its indexes and its validator. If one of these is refused, the log has it, and the server starts nevertheless. *)

  val failed : string -> exn -> unit
  (** What writes that. *)

  val cursor :
    'a t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> ?project:_ Projection.t -> unit -> R.Collection.cursor
  (** For [publish]. With [project] only these fields are sent. *)

  val upsert : 'a t -> ?multi:bool -> where:Filter.t list -> Update.t -> int * string option
  (** Changes what matches, or makes a document of it. Returns how many it were, and the id of a new one. *)
end
