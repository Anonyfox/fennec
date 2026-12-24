(** The collection DECLARATION — pure and instance-free, shared by server and browser (what the
    [@@deriving collection] deriver generates): name + shape + indexes. The server attaches it to a
    reactive instance at boot; the browser binds it to the live client.

    {[ (* store/task.ml — the WHOLE model in one file *)
       type t = {
         id : string;
         title : string;   [@non_empty] [@max_len 200]
         status : string;  [@one_of [ "todo"; "doing"; "done" ]]
       }
       [@@deriving collection ~name:"tasks"]
       let () = [%index unique title]                         (* declared, reconciled at boot *)
       (* downstream: Task.find ~where:[%q status = "doing"] () *) ]}
*)

(** The declaration of a collection of ['a] documents. *)
type 'a t

(** [v ?indexes name codec] declares the collection [name] with document shape [codec] (and optional
    indexes). Every declaration is also recorded for {!declared}. *)
val v : ?indexes:Index.t list -> string -> 'a Sift.t -> 'a t

(** A declaration with its document type hidden — for walking every declared collection. *)
type declared = Declared : 'a t -> declared

(** Every collection declared in the linked program ({!v}, i.e. every [@@deriving collection]), in
    declaration order. The server opens all of them at boot — collection, indexes, validator — before
    any request or workflow runs. *)
val declared : unit -> declared list

(** The collection's name. *)
val name : 'a t -> string

(** The document shape that writes validate against and reads decode through. *)
val codec : 'a t -> 'a Sift.t

(** The indexes passed to {!v} (see {!all_indexes} for the full set). *)
val indexes : 'a t -> Index.t list

(** The mongod validator document derived from the shape ({!Json_schema.validator}). *)
val validator : 'a t -> Bson.t

(** [index collection [ … ]] declares the collection's indexes, co-located with the model:
    [Def.index collection Index.[ unique [ asc Fields.email ]; asc Fields.team ]]. Several of them
    add up. Reconciled at boot by the runtime. *)
val index : 'a t -> Index.t list -> unit

(** Every declared index (those passed to {!v} plus those via {!index}). *)
val all_indexes : 'a t -> Index.t list
