(** What Fennec itself says to a visitor of an app: what is wrong in a form, why a login is refused, that there is no connection. It belongs into
    [texts/] like all that the app says, and comes with a translation where one is known here. *)

val said : (string -> bool) -> Said.t list
(** What an app may say that has this word somewhere in its files. *)

val is_own : Said.t -> bool

val in_a_script : string -> string
(** The longest part of it that stands in a script which says it. *)

val translated : lang:string -> string -> string option
