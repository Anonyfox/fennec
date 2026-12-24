(** How far a dune is with what it builds, asked of dune itself (over its RPC) and without ever waiting for an answer.

    {[
      let dune = Dune_progress.of_build_dir "_build" in
      (* every now and then: *)
      match Dune_progress.steps dune with
      | Some { finished; known } -> Printf.printf "%d of %d steps" finished known
      | None -> ()
    ]} *)

(** A dune that may be building. *)
type t

(** [known] grows while dune finds out what there is to do. *)
type steps = { finished : int; known : int }

(** The dune that builds into this folder, whether it runs already or not. *)
val of_build_dir : string -> t

(** What dune said last. [None] while there is nothing to say: no dune, or none that builds. Never waits, never raises. *)
val steps : t -> steps option

(** End the conversation. The next {!steps} begins a new one. *)
val close : t -> unit
