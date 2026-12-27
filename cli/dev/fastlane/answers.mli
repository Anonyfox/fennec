(** How long the hooks took, so that "they feel slow" is something to read. *)

val record : dir:string -> harness:string -> tool:string -> kind:string -> outcome:string -> ms:float -> unit
(** One more answer of a dev server. It never fails. *)

val summary : dir:string -> string
(** Of the last 500: [answers=N], and for each kind and outcome [answer.<kind>.<outcome>=n=… p50=…ms p90=…ms]. [""] if there are none. *)
