(** Where a place of the text that the parser read is in the file that its author wrote. *)

type t

(** At [from] the author wrote [length] bytes, and the parser read [new_length] others at [to_]. All else is the same. *)
type change = { from : int; length : int; to_ : int; new_length : int }

(** The changes of a source, in their order. *)
val make : string -> change list -> t

(** Whether both texts have everything at the same place. *)
val is_unchanged : t -> bool

(** The line and column in the file. *)
val in_source : t -> Lexing.position -> Lexing.position

(** The other way round, for the cursor in an editor. *)
val as_read : t -> Lexing.position -> Lexing.position
