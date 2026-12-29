(** What to do with a copy that could not be loaded, as its files were not all of the same build: a compiler was just replacing one of them. The app has done nothing wrong then, and
    most often it is over at once. So it is tried again without a word, and only what still does not fit after that is told. *)

type t

val create : unit -> t

val again : t -> float option
(** In so many seconds: 0.15, then 0.3, 0.6 and 1.2. [None] when that was the last time. *)

val is_over : t -> unit
(** Something else was compiled, which begins from the start. *)
