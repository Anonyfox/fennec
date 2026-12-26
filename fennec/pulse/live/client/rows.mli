(** Which rows of a collection somebody watches. A file of [web/publications/] says it once, in its [query], and both sides use it: the server
    sends these rows, and the browser reads them from what it has, with what it has only just changed itself.

    {[ let query ~(room : string) ~(limit : int) =
         Message.query ~where:Message.([%q room = room]) ~sort:Message.([%sort at desc]) ~limit ~total:true () ]} *)

type ('doc, 'row) shape = Whole : ('doc, 'doc) shape | Part of 'row Projection.t

type ('doc, 'row) t = private {
  collection : 'doc Def.t;
  where : Filter.t list;
  sort : Sort.t option;
  limit : int option;
  total : bool;
  shape : ('doc, 'row) shape;
}

val of_ : 'doc Def.t -> ?where:Filter.t list -> ?sort:Sort.t -> ?limit:int -> ?total:bool -> unit -> ('doc, 'doc) t
(** What [Message.query] is. With [total] it is counted, too, how many there are without the limit. *)

val fields : 'row Projection.t -> ('doc, _) t -> ('doc, 'row) t
(** Only these fields, see [Pulse.fields]. *)

val fields_of : _ t -> Bson.t option

(** {1 In a component}

    For as long as it is there. Several that ask for the same share one subscription. *)

val live : 'p Publication.t -> 'p -> (_, 'row) t -> 'row list Fur.signal
val subscribe : 'p Publication.t -> 'p -> bool Fur.signal
val total : 'p Publication.t -> 'p -> int Fur.signal
