(** The ambient client facade — Meteor's [Meteor.connect] / [Meteor.subscribe] / [Meteor.call] over
    the ONE page connection recorded by {!connect}. No [client] threading; pairs with the per-model
    read verbs ([Task.find …], from [@@deriving collection]) or a {!Collection} view to give the full
    Meteor surface.

    {[ (* the ambient client surface — Meteor's verbs, typed *)
       open Task                                            (* the model: brings fields + find/project into scope *)
       let ready = Pulse.subscribe ~name:"tasks" ()        (* Meteor.subscribe (component-scoped) *)
       let live  = find ~where:[%q title <> ""] ~sort:[%sort title asc] ()          (* Task.find *)
       let _ = Pulse.call Site_methods.add_task "buy milk" (* Meteor.call (optimistic if ?stub) *) ]}
*)

(** What the browser watches live, by its name and the types of its parameters. *)
module Publication = Fennec_pulse_method.Publication

(** What a method takes and gives, declared once for both sides. *)
module Method = Fennec_pulse_method.Method

(** Conditions on what is stored, as [[%q …]] makes them. {!Filter.none} is met by nothing. *)
module Filter = Fennec_pulse_sift.Filter

(** Open the page connection with options — another path than the server's default, or PWA
    persistence ([~persist:"app"]) — and record it as the ambient one. Rarely needed: the page connects
    on its own, at the default path, the first time a component subscribes, queries or calls. Call it at
    module init, before any of those. Same options as {!Ddp_client.connect}. *)
val connect : ?path:string -> ?persist:string -> ?chrome:bool -> unit -> unit

(** Subscribe to a server publication: its live data streams into the local cache (read it with the
    model's [find]) for the calling component's lifetime — auto-stops on cleanup; returns the [ready]
    signal. Meteor's [Meteor.subscribe]. Pulse live data is what users share and the server keeps; what one
    component alone knows is local state, a {!Fur.signal}. [~name] names the publication (by default a collection's own
    name). For one that takes params, {!subscribe_with}. (For an explicit stoppable handle,
    {!Ddp_client.subscribe}.) *)
val subscribe : name:string -> unit -> bool Fur.signal

(** [subscribe_with p params] — subscribe to a publication that takes params, through its shared
    {!Publication.t}: [Pulse.subscribe_with Message.in_room (room, 50)]. The params are typed by the
    publication's own codec, so a name or param drift is a compile error. Like every subscription it
    lives as long as the component: to change the params, remount it — key it by them
    ([<Feed key=(string_of_int n) limit=(n) />], "load older"). Otherwise exactly {!subscribe}. *)
val subscribe_with : 'p Publication.t -> 'p -> bool Fur.signal

(** How many documents a publication with [~total:true] has, however few of them its [~limit] sends: live, and 0 until it is
    ready. Subscribe to it as usual.

    {[ let _ = Pulse.subscribe ~name:"entries" () in
       let entries = Entry.find ~sort:Entry.([%sort at desc]) () and all = Pulse.total ~name:"entries" () in
       <p>{List.length !entries}" of "{!all}</p> ]} *)
val total : name:string -> unit -> int Fur.signal

(** {!total} of a publication that takes params. *)
val total_with : 'p Publication.t -> 'p -> int Fur.signal

(** Call a method from the client (Meteor's [Meteor.call]), typed by its {!Method.t} contract —
    optimistic if it declares a stub.
    The result arrives in the returned signal: [None] while in flight (show a loading state while the
    method runs), then [Some (Ok r)] or [Some (Error (code, reason))]. *)
val call : ('a, 'r) Method.t -> 'a -> ('r, string * string) result option Fur.signal

(** Connection state / buffered-write count, for offline affordances (ambient). *)
val status : unit -> [ `Connected | `Connecting | `Waiting ] Fur.signal

(** How many method calls are buffered or not yet acknowledged (0 once everything is flushed and
    confirmed); pinned to 0 during SSR. *)
val pending_writes : unit -> int Fur.signal

(** The subscriptions of this page that the server refused, each with a code and the reason, as in the
    [Error] of a {!call}: ["403"] for [Fennec.forbidden "Members only"], ["404"] for a name that nobody
    publishes, ["500"] for a publication that failed. Such a subscription never becomes ready.

    {[ match List.assoc_opt "dens" !(Pulse.refused ()) with
       | Some (_, reason) -> <p>{reason}</p>
       | None -> if !ready then <Dens /> else <p>"Loading…"</p> ]} *)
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

(** {2 Declaring a method + reading its caller — the [web/methods/] side}

    The same facade covers the server-authority half. A [web/methods/*.mlx] file lowers to {!method_} (the
    fur ppx derives the wire contract from the function's signature); you rarely write it by hand. Inside a
    handler — or its [let%authorize] guard — the caller is AMBIENT: {!user_id} is Meteor's [this.userId],
    {!forbidden} denies. No [inv] parameter is threaded, so a method just declares its real params.

    {[ (* web/methods/save_article.mlx *)
       let save_article (d : Draft.t) : string = ...
       let%authorize save_article (_ : Draft.t) = ignore (Pulse.signed_in ()) ]} *)

(** The caller context of the executing method — opaque; read it through {!user_id} / {!remote_ip}. Named
    only to type a raw {!method_} [~server] handler (the sugar uses the ambient accessors instead). *)
type invocation

(** Define (declare) a method. The fur ppx emits this for a [web/methods/] file (contract derived from the
    signature); it also stands alone as a hand-written escape hatch. The [~server] handler runs
    server-side only — the client build strips it — and reads its caller through {!user_id}. Invoke the
    result from a component with {!call}. *)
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
    a handler body or a [let%authorize] guard. On the server it is [Accounts.me ()] — the same caller in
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
    (not a generic failure) that reaches the client. Typically from a [let%authorize] guard. *)
val forbidden : ?reason:string -> unit -> 'a

(** Raised by {!forbidden} to deny a method call ([Fur.Forbidden]). *)
exception Forbidden of string

(** [limit ~name ~burst ~per_second ()] — charge the ambient caller one token from [name]'s bucket
    (Meteor's [DDPRateLimiter] rule): each caller — the signed-in user, else the peer IP, of IPv6 its
    network — holds up to [burst] tokens, refilled at [per_second]; an empty bucket denies the call with
    {!Forbidden} ["Slow down — try again in a moment"]. A method file says it in one attribute instead:
    [let[@limit 10, 1.] send_message (room : string) (body : string) : Message.t = …] (10 at once, then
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
