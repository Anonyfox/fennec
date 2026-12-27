(** What saves have come to that nobody has been told of. A verdict waits for the tests and for the server that serves the saved files; when the next save comes before that,
    the two are told as one, and nothing gets lost.

    {[
      let untold = Untold.saved None ~now [ "server.ml" ] in
      let untold = Untold.served untold Backend_restart in
      let untold = Untold.tested untold No_tests in
      if Untold.is_whole untold then …
    ]} *)

type t

val saved : t option -> now:float -> string list -> t
(** These files. What is untold of earlier ones stays with it, but who looks at the app and the tests have to have it anew. *)

val warned : t -> Diagnostics.problem list -> t
(** What was said of files that are accepted. *)

val served : t -> Verdict.served_change -> t
val tested : t -> Verdict.tests -> t

val is_whole : t -> bool
(** Both are there. *)

val files : t -> string list
val since : t -> float

val wants_server : t -> bool
(** It is true once a new server serves. *)

val verdict : t -> now:float -> affected:Affected.t -> Verdict.build_ok
