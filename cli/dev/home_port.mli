(** The first port of a project's [fennec dev]: 4000, or if another project's [fennec dev] has that one, the next hundred that is free. It stays the project's, for its
    address is in bookmarks. Any other program at 4000 moves nobody: it is named, and goes. *)

val of_project : root:string -> int
(** The one that it has. *)

val choose : is_free:(int -> bool) -> is_anothers:(int -> bool) -> root:string -> int
(** The same, and if it has none yet, the one that it gets. *)
