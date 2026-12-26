(** Typed request extraction — the input half of an action. JSON request bodies decode straight
    through the {!Sift} model (the API-input counterpart of {!Form.parse}); path/query scalars
    coerce with the stdlib. HTML form bodies go through {!Form.parse}.

    {[ let create conn =
         match Action.json Post.codec conn with     (* API: JSON in *)
         | Ok post -> save post; Respond.model ~status:201 conn Post.codec post
         | Error errs -> Respond.errors conn errs ]} *)

(** The connection type the readers take (Paw's, re-exported). *)
module Conn = Paw.Conn

(** The raw request body. *)
val body : Conn.t -> string

(** Parse a JSON request body: decode it into a codec's type — validation/refinements apply exactly as for
    forms; a malformed body or a failed check returns per-field errors. *)
val json : 'a Sift.t -> Conn.t -> ('a, Sift.error list) result

(** [input ?inject ?ignore codec conn] parses the request into [codec]'s type from whichever format
    the client sent: a JSON body ([Content-Type: application/json]) via {!json}, otherwise an HTML
    form body via {!Form.parse} (so [~inject]/[~ignore] apply). One handler, both clients. *)
val input :
  ?inject:(string * string) list -> ?ignore:string list -> 'a Sift.t -> Conn.t -> ('a, Sift.error list) result

(** A form if the client says that it sends one, and else JSON. A mistake is answered by itself: a 422 with each of its fields, a 400 for what is no JSON. An address for machines gets it as its second
    plain argument: [let post key { url; slug } = …].
    @raise Sift.Invalid with the mistakes *)
val sent : 'a Sift.t -> Conn.t -> 'a

(** A path parameter (e.g. [:id]). *)
val path : Conn.t -> string -> string option

(** A query-string parameter. *)
val query : Conn.t -> string -> string option

(** A path parameter parsed as an integer ([None] when absent or not an integer). *)
val path_int : Conn.t -> string -> int option

(** A query-string parameter parsed as an integer ([None] when absent or not an integer). *)
val query_int : Conn.t -> string -> int option

(** A query scalar with a fallback (e.g. pagination [?page=]). *)
val query_default : default:string -> Conn.t -> string -> string

(** An integer query parameter with a fallback for when it is absent or not an integer. *)
val query_int_default : default:int -> Conn.t -> string -> int
