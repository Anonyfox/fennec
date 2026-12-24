(** Canonical S-expressions, what dune's machine interfaces speak: an atom is [<length>:<bytes>], a list [(…)].

    {[
      Csexp.parse "(2:id1:7)" = List [ Atom "id"; Atom "7" ]
      Csexp.to_string (List [ Atom "id"; Atom "7" ]) = "(2:id1:7)"
    ]} *)

(** An atom is any text, a number as well. *)
type t = Atom of string | List of t list

(** The value as dune reads it. *)
val to_string : t -> string

(** The one value [s] begins with. Raises [Failure] on anything else, a cut-off value included. *)
val parse : string -> t

(** [take s] is the value [s] begins with and what follows it, or [None] when the rest of it has yet to come: for reading
    from a socket. Raises [Failure] on what is no canonical S-expression. *)
val take : string -> (t * string) option

(** The value of a field of a record, [((name value) …)]. *)
val field : string -> t -> t option

(** The same where the value is an atom, [""] if it is not there. *)
val atom : string -> t -> string

(** The same where it is a list: the atoms in it, [[]] if it is not there. *)
val atoms : string -> t -> string list

(** The records of a kind in a description of dune's, [((library ((name …) …)) (executables (…)) …)]. *)
val records : string -> t -> t list
