(** What a component does with the server, over the ONE connection of the page, which opens by itself. What it watches live is a file of
    [web/publications/], and what it does is one of [web/methods/]:

    {[ let messages = Messages_in_room.live ~room ~limit in      (* the rows, now and as they change *)
       let sent = Send_message.call ~room ~body in               (* None, then Some (Ok message) or Some (Error (code, reason)) *) ]} *)

(** Conditions on what is stored, as [[%q …]] makes them. {!Filter.none} is met by nothing. *)
module Filter = Fennec_pulse_sift.Filter

(** Open the page connection with options — another path than the server's default, or PWA
    persistence ([~persist:"app"]) — and record it as the ambient one. Rarely needed: the page connects
    on its own, at the default path, the first time a component subscribes, queries or calls. Call it at
    module init, before any of those. Same options as {!Ddp_client.connect}. *)
val connect : ?path:string -> ?persist:string -> ?chrome:bool -> unit -> unit

(** Of what somebody watches, only these fields, and the [_id]: a list does not need the whole of large documents. Nothing else reaches the page or
    the socket. The rows are objects with these fields, and are filtered and sorted by nothing that is not among them.

    {[ let card = [%fields name; city; score]                                              (* den.ml *)
       let query () = Den.query ~sort:Den.([%sort score desc]) () |> Pulse.fields Den.card  (* web/publications/dens.ml *)
       {each !(Dens.live ()) (fun den -> <li>{den#name}</li>)}                             (* a component *) ]} *)
val fields : 'row Projection.t -> ('doc, _) Rows.t -> ('doc, 'row) Rows.t

(** Connection state / buffered-write count, for offline affordances (ambient). *)
val status : unit -> [ `Connected | `Connecting | `Waiting ] Fur.signal

(** How many method calls are buffered or not yet acknowledged (0 once everything is flushed and
    confirmed); pinned to 0 during SSR. *)
val pending_writes : unit -> int Fur.signal

(** The subscriptions of this page that the server refused, each with a code and the reason, as in the
    [Error] of a method: ["403"] for [Fennec.forbidden "Members only"], ["404"] for a name that nobody
    publishes, ["500"] for a publication that failed. Such a subscription never becomes ready.

    {[ match List.assoc_opt "my_dens" !(Pulse.refused ()) with
       | Some (_, reason) -> <p>{reason}</p>
       | None -> if !(My_dens.ready ()) then <Dens /> else <p>"Loading…"</p> ]} *)
val refused : unit -> (string * (string * string)) list Fur.signal

(** The per-model client view (Meteor's collection object): bind once, then call verbs with no
    handle. [module Tasks = Pulse.Collection (Task)] then [Tasks.find ~where:[%q …] ()] /
    [Tasks.project [%fields …] ()]. Reads only (writes go through methods), and live: [find] returns a
    signal that re-renders its readers when the subscribed documents change — watch a collection for
    changes with no polling. *)
module Collection (M : sig
  type doc
  val collection : doc Def.t
end) : sig
  val find : ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> M.doc list Fur.signal
  val project :
    'o Projection.t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'o list Fur.signal
end

(** {2 In a method}

    A file of [web/methods/] says who may call it, what it does, and, where the page should not wait, what will probably come of it:

    {[ (* web/methods/add_note.ml *)
       let access = signed_in
       let call ~(text : string) me : Note.t = Note.create { Note.id = ""; author = me; text }
       let optimistic ~text = Note.create { Note.id = ""; author = ""; text } ]}

    A component calls it: [Add_note.call ~text:"dig"]. Who asks is there for whatever the method uses, too: [Accounts.me ()]. *)

(** Random ids — Meteor's [Random]: generate an id for a document, an invite code, a slug suffix, the
    same on the server and in the browser. It includes [Stdlib.Random], so [open Pulse] never shadows
    [Random.int]. Not for secrets: a token that must be unguessable comes from the server's
    [Random.secret] (the server facade [Fennec_pulse_app.Random]). *)
module Random : sig
  include module type of Stdlib.Random

  (** [id ()] — a 17-character id from the unmistakable alphabet (no 0/O, 1/l look-alikes), the
      kind an insert mints for [_id]; [~n] sets the length. *)
  val id : ?n:int -> unit -> string
end

(**/**)

(** {2 What the files of web/publications/ and web/methods/ become} *)

(** What the browser watches live, by its name and the types of its parameters. *)
module Publication = Fennec_pulse_method.Publication

(** What a method takes and gives, declared once for both sides. *)
module Method = Fennec_pulse_method.Method

(** Call a method from the client (Meteor's [Meteor.call]), typed by its {!Method.t} contract —
    optimistic if it declares a stub.
    The result arrives in the returned signal: [None] while in flight (show a loading state while the
    method runs), then [Some (Ok r)] or [Some (Error (code, reason))]. *)
val call : ('a, 'r) Method.t -> 'a -> ('r, string * string) result option Fur.signal

(** Who calls, for {!method_}. *)
type invocation

(** What such a file becomes. The [server] of it is not in the browser. *)
val method_ :
  string ->
  args:'a Sift.args ->
  result:'r Sift.t ->
  ?stub:(Method.sim_writes -> 'a -> unit) ->
  ?server:(invocation -> 'a -> 'r) ->
  unit ->
  ('a, 'r) Method.t

(** Read the current user's id inside a method: the AMBIENT caller of the executing method — Meteor's
    [this.userId]. No [inv] parameter: call it inside
    a method. On the server it is [Accounts.me ()] — the same caller in
    a publication, and the request's signed-in user in a route or render. [None] for an anonymous caller,
    and always on the client (where a ~server body never runs; a component's signed-in user is the
    [Accounts.current_user_id ()] signal). *)
val user_id : unit -> string option

(** The signed-in caller, where there must be one — the sign-in guard itself: an anonymous caller is
    refused with {!Forbidden} ["Sign in first"] (a ["403"] method error). On the server it is
    [Accounts.signed_in ()]. *)
val signed_in : unit -> string

(** The ambient caller's peer IP when the transport knows it ([None] off-connection). *)
val remote_ip : unit -> string option

(** Deny the executing method — raises {!Forbidden}, which the server turns into a clean 403 method error
    (not a generic failure) that reaches the client. *)
val forbidden : ?reason:string -> unit -> 'a

(** Raised by {!forbidden} to deny a method call ([Fur.Forbidden]). *)
exception Forbidden of string

(** [limit ~name ~burst ~per_second ()] — charge the ambient caller one token from [name]'s bucket
    (Meteor's [DDPRateLimiter] rule): each caller — the signed-in user, else the peer IP, of IPv6 its
    network — holds up to [burst] tokens, refilled at [per_second]; an empty bucket denies the call with
    {!Forbidden} ["Slow down — try again in a moment"]. A method file says it in one attribute instead:
    [let[@limit 10, 1.] call ~(room : string) ~(body : string) me : Message.t = …] (10 at once, then
    one a second, per caller). Server-side; process-wide across the worker domains. *)
val limit : name:string -> burst:int -> per_second:float -> unit -> unit

(** Answer the executing method "Not found" — what the caller may not see reads as what doesn't exist.
    Raises {!Missing}; the client sees a ["404"] method error. *)
val not_found : unit -> 'a

(** Raised by {!not_found} ([Fur.Missing]). *)
exception Missing

(** Refuse the executing method's input, telling the caller [reason]: the client sees a ["422"] method
    error with it. Raises {!Invalid} — {!Fennec.invalid} from a workflow is the same refusal. *)
val invalid : ?field:string -> string -> 'a

(** Raised by {!invalid} ([Fur.Invalid]). *)
exception Invalid of { field : string option; reason : string }

(**/**)
