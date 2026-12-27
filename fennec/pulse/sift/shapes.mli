(** What each collection holds, as text: `./shop collections` says it, and `fennec release` keeps it in `.fennec/collections.txt`, where a change
    of the data is seen in review and the next release compares with it.

    {v
    orders
      _id: id
      note?: text
      status: text
        one_of paid
        one_of shipped
      lines: list
        min_items 1
      lines[]: record
      lines[].slug: text
    v} *)

type field = {
  path : string;  (** [lines[].slug]; of a map [prices{}]; of one kind of several [payment<card>.last4] *)
  may_miss : bool;  (** written as [note?] *)
  kind : string;
  rules : string list;
}

type t = (string * field list) list
(** Each collection by its name. A field comes after the one that it is in. *)

val declared : unit -> t
(** Those of this program, by name. *)

val to_text : t -> string
val of_text : string -> t
