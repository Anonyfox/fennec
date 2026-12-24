(** Typed modifiers over field handles — the $-operators with the strings taken out of app code.
    Combine with {!all} (grouped by operator); {!raw} keeps the full surface reachable. New values
    meet the checks of their field, as in a save: {!to_bson}, and so each update, raises
    [Sift.Invalid] with all that is wrong.

    {[ let _ = T.update tasks ~where:[%q id = x] [%set status = "done"]   (* the [%set] DSL *)
       let _ = Update.(all [ set Fields.status "done"; inc Fields.n 1; push Fields.tags "t" ]) ]}
*)

type t

(** Set the field to this value. A [None] and an empty list take the field away, as a save does. *)
val set : 'a Sift.field -> 'a -> t

val unset : 'a Sift.field -> t
val inc : int Sift.field -> int -> t
val inc_f : float Sift.field -> float -> t
val push : 'a list Sift.field -> 'a -> t
val add_to_set : 'a list Sift.field -> 'a -> t
val pull : 'a list Sift.field -> 'a -> t
val pull_all : 'a list Sift.field -> 'a list -> t
val pop_first : _ list Sift.field -> t
val pop_last : _ list Sift.field -> t

(** Set the field to [v] only if [v] is less/greater than the current value ($min/$max). *)
val min : 'a Sift.field -> 'a -> t
val max : 'a Sift.field -> 'a -> t

val mul : int Sift.field -> int -> t
val mul_f : float Sift.field -> float -> t

(** Set only on an upsert-insert ($setOnInsert). *)
val set_on_insert : 'a Sift.field -> 'a -> t

(** Rename a field to another field of the same type ($rename). *)
val rename : 'a Sift.field -> to_:'a Sift.field -> t

(** Make a stored document this whole value, given as its codec encodes it: its fields are set, but for the [_id], and those that
    the encoding leaves out (a [None], an empty list) are taken away. Fields that the model does not have stay. What a [save]
    is, on the server and in its simulation. *)
val whole : 'a Sift.t -> Bson.t -> t

(** Several changes in one. They can be of any number, for example what somebody has changed in a form: with none,
    nothing happens to the documents. *)
val all : t list -> t

(** For an operator that has no function here, as [{$bit: {flags: {or: 4}}}]. Raises [Invalid_argument] for a whole
    document, which is a [save], and for a pipeline. *)
val raw : Bson.t -> t

val to_bson : t -> Bson.t
