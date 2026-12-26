(** A typed publication: {b one shared value} carrying the wire name and the codec of its subscription
    params, like {!Method}. Declare it once in shared code (beside the collection). The server attaches
    the window to it ([Pulse.publish_with]); a component subscribes through it ([Pulse.subscribe_with]).
    A misspelt name, a missing param or a param of the wrong type is a compile error, never a feed that
    is silently empty.

    {[ (* collections/message.ml: shared *)
       let in_room = Pulse.Publication.define "room.messages" ~params:Sift.(a2 string int)   (* room, how many *)
       (* server: *)
       Pulse.publish_with Message.in_room Message.collection
         ~where:(fun ~user_id:_ (room, _) -> Message.([%q room = room]))
         ~limit:(fun (_, n) -> min n 500)
       (* a component: *)
       let ready = Pulse.subscribe_with Message.in_room (room, 50) ]} *)

(** A publication whose subscriptions carry params of type ['p]. *)
type 'p t

(** [define name ~params] — [params] is the positional codec: [Sift.a0] (none), [Sift.a1 Sift.string],
    [Sift.(a2 string int)] … *)
val define : string -> params:'p Sift.args -> 'p t

(** The wire name a subscription names. *)
val name : _ t -> string

(** The params as the wire carries them. *)
val encode : 'p t -> 'p -> Bson.t list

(** The params a subscription sent, or [None] when they don't fit the codec (a hand-made or stale
    client). *)
val decode : 'p t -> Bson.t list -> 'p option

(** {2 On the wire} *)

(** Which subscriptions are one: the same name and the same encoded params. The data that the server puts into a page lies under this
    key, and the browser looks for it there.

    {[ let seed_key name params = "ddp:" ^ Publication.key name params in
       ignore (seed_key "room.messages" [ Bson.str "lobby"; Bson.int 50 ]) ]} *)
val key : string -> Bson.t list -> string

(** The collection that has the totals of publications ([Pulse.total]): for each subscription a document by its {!key}. *)
val totals : string

(** The fields of such a document that says so many. *)
val total : int -> (string * Bson.t) list

(** How many such a document says. *)
val total_of : Bson.t -> int
