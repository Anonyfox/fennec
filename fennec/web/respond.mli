(** Content negotiation + JSON output: one resource action serves a browser (HTML) and an API client
    (JSON) off the same handler. JSON is encoded straight from the {!Sift} model, so the wire shape
    matches the DB + form shape — no separate serializer.

    {[ let show conn post =
         Respond.negotiate conn
           ~html:(fun c -> View.document c (Posts_view.show post))
           ~json:(fun c -> Respond.model c Post.codec post) ]} *)

(** The connection type responders take (Paw's, re-exported). *)
module Conn = Paw.Conn

(** Whether the client prefers JSON (walks the Accept header in order; HTML is the default). A
    JSON-API handler can branch on this; HTML and JSON are otherwise kept as separate code paths. *)
val prefers_json : Conn.t -> bool

(** Whether it is a browser that wants a page: it names HTML, where a program says nothing or [*/*]. *)
val names_html : Conn.t -> bool

(** Answer with a raw BSON value as JSON — the {e relaxed} dialect (plain numbers), matching
    {!model}; the canonical [$numberInt]-wrapped forms are the driver's wire format, never an API
    response. *)
val bson : ?status:int -> Conn.t -> Bson.t -> Conn.t

(** Answer with ONE model value, encoded through its codec. *)
val model : ?status:int -> Conn.t -> 'a Sift.t -> 'a -> Conn.t

(** Answer with a LIST of model values. *)
val models : ?status:int -> Conn.t -> 'a Sift.t -> 'a list -> Conn.t

(** Answer ONE application error in the SAME envelope the framework funnel speaks —
    [{"error","status"}], exactly what [Paw.Request_error.as_json] renders for a 404/405/500 (the
    agreement is test-locked) — so a consumer branches on one format no matter who produced the
    error. [headers] carries the error's protocol side-band ([WWW-Authenticate], [Retry-After], …):
    [Respond.error ~status:401 ~headers:[ ("www-authenticate", {|Bearer realm="api"|}) ] conn "missing bearer token"]. *)
val error : ?headers:(string * string) list -> status:int -> Conn.t -> string -> Conn.t

(** The per-field detail — the canonical {!Form.summary} shape:
    [{ form_errors: [..], field_errors: { field: [..] } }] (zod's [flatten] shape). *)
val error_envelope : Sift.error list -> Bson.t

(** Answer what {!Action.json} and {!Action.input} found wrong ([422], and [400] for a body that is no JSON at all): the {!error} envelope extended with the
    {!error_envelope} field detail — [{"error":"validation failed","status":422,form_errors,field_errors}] —
    so invalid input reads like every other error AND names the fields. *)
val errors : ?status:int -> Conn.t -> Sift.error list -> Conn.t

(** A typed handler outcome (ASP.NET [TypedResults] / a return-type union) — a JSON-API handler
    returns one of these and {!api} renders it with the right status, instead of hand-building the Conn.

    {[ let show conn = Respond.api conn Post.codec (match find (Action.path conn "id") with
                                                    | Some p -> Ok_ p | None -> Not_found) ]} *)
type 'a outcome =
  | Ok_ of 'a  (** 200 + the value *)
  | Created of 'a  (** 201 + the value *)
  | No_content  (** 204 *)
  | Not_found  (** 404 *)
  | Invalid of Sift.error list  (** 422 + the error envelope *)
  | Redirect of string  (** 303 to a location *)

(** Render a typed {!outcome} to a JSON response with the matching status code. *)
val api : Conn.t -> 'a Sift.t -> 'a outcome -> Conn.t
