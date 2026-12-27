(** A file of translations as translators and their programs know it, [texts/de.po]:

    {v
    #: web/apps/shop/cart.mlx:12
    msgctxt "status"
    msgid "Open"
    msgstr "Offen"
    v} *)

type entry = {
  comments : string list;  (** the lines that begin with [#], as they are, but for {!field-places} and {!field-fuzzy} *)
  places : string list;  (** [#:], where it is said *)
  fuzzy : bool;  (** somebody has to look at it: it counts as not translated *)
  context : string option;
  text : string;
  many : string option;
  translated : string list;  (** one, or a form each *)
  gone : bool;  (** said nowhere any more, [#~]: kept for the day that it comes back *)
  line : int;
}

type t = { head : (string * string) list; head_comments : string list; entries : entry list }

val parse : string -> (t, int * string) result
(** or in which line it is wrong *)

val print : t -> string

(** What an entry is known by, in the file and in the program. *)
val key : ?context:string -> string -> string

val key_of : entry -> string
val is_translated : entry -> bool
