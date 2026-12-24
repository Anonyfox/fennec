(** Which method a route answers, the same for {!Pipeline.on} and for {!Route_table}. What path it answers is {!Paw_pattern}'s. *)

(** [meth_matches want got] — does a request method [got] satisfy a route declared for [want]?
    A [GET] route also answers [HEAD] (the body is stripped downstream). *)
val meth_matches : Http.meth -> Http.meth -> bool
