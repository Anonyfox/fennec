(** At the end of each compiled file stands with which interfaces it was compiled, directly or through others: names with the digest of each. Two files that were compiled with different ones of the
    same name cannot be used together.

    It is all that changes in a file when somebody whom it goes back to means the same as before and is another file all the same. Then the list is written anew instead of the compiler doing all
    of its work again. *)

type t = (string * Digest.t option) list
(** As the compiler has them. Without a digest it is only known that there is one of the name. *)

val of_interface : string -> t
(** Of the text of a [.cmi]: itself first. @raise Failure when it is none *)

val of_code : string -> t
(** Of the text of a [.cmo]. @raise Failure when it is none *)

val in_interface : string -> t -> string
val in_code : string -> t -> string
(** The text with this list instead of its own. *)

val renewed : t -> now:(string -> t option) -> t
(** The list as a compiler would write it today. [now] has the lists of those interfaces that have become others: whoever goes back to one goes back to all in its list. What one of them does
    not go back to any more is left in, for that can have come in some other way. *)

val has_lost : before:t -> now:t -> bool
(** Whether it does not go back to somebody any more. *)
