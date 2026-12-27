(** A [js_of_ocaml] that was started before there was anything to do for it.

    It takes 35 ms for a small module, of which 28 are the same each time: it starts, and reads the JavaScript that belongs to OCaml. Files with more of such come after that. So it is
    given one that is its own input, at which it waits as long as nothing comes. When a module is there it goes on, needs 7 ms, and has made what it makes at any other time. *)

type t

val start : folder:string -> gate:string -> reads:string list -> string list -> t option
(** The words have this gate among the files. What is in the files that it [reads] counts as it is now. If this program ends, so does the one that waits. *)

val is_good : t -> bool
(** Whether it runs and has read what these files say now. *)

val go : t -> Spawn.t
val close : t -> unit
