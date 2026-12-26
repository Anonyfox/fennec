(** RPC method declaration — the isomorphic seam behind [web/methods/]. INTERNAL: the public face is
    [Pulse] — {!method_}, {!user_id}, {!remote_ip}, {!forbidden} and {!Forbidden} are re-exported there
    ([Pulse.method_] &c.), and downstream code names only [Pulse]. This module additionally exposes the
    server-install seam ({!install}, {!install_context}) that the [fennec.pulse.app] facade wires up.

    {!method_} fuses a method's wire contract + optimistic stub + server handler in one place: decl + stub
    are isomorphic (client bundles AND server), the [~server] handler is server-only (registered through
    the {!install}ed seam, stripped from the client build by the fur ppx). *)

(** The context a server handler receives — an isomorphic mirror of the server's invocation. The raw
    {!method_} [~server] handler still gets it explicitly; the [web/methods/] sugar instead reads its caller
    through the AMBIENT accessors below, so a method just declares its real params. *)
type invocation = {
  user_id : string option;
  remote_ip : string option;
  is_simulation : bool;
  login_session : string option;
  set_user_id : ?login_session:string -> string option -> unit;
}

(** The AMBIENT caller of the executing method — Meteor's [this.userId]. No [inv] parameter: a handler body
    or its [access] calls [Rpc.user_id ()] directly. [None] for an anonymous call (or outside a
    method, e.g. on the client, where a ~server body never runs). *)
val user_id : unit -> string option

(** The ambient caller's peer IP when the transport knows it ([None] off-connection). *)
val remote_ip : unit -> string option

(** Whether the ambient caller has a token left in [name]'s bucket, which it pays with. Always, where no
    server is linked. *)
val charge : name:string -> burst:int -> per_second:float -> bool

(** Server seam (like {!install}): the facade installs readers over the invocation it binds around each
    handler, and what {!charge} does. Userland does not call this. *)
val install_context :
  user_id:(unit -> string option) ->
  remote_ip:(unit -> string option) ->
  charge:(name:string -> burst:int -> per_second:float -> bool) ->
  unit

(** What answers a call that a test of the server makes, by its name and what it takes. Only [Fennec_testing] sets it. *)
val answering : (string -> Bson.t list -> Bson.t) option ref

(** Raised by a method (or its [access]) to DENY a call. The server turns it into a clean
    method error — code ["403"], [reason] carried through — that reaches the client, rather than a
    generic failure. *)
exception Forbidden of string

(** Raised for a record that isn't there — or isn't there for the caller (hidden reads as absent). The
    server answers a method with code ["404"], reason ["Not found"]. *)
exception Missing

(** [forbidden ?reason ()] denies the current call by raising {!Forbidden}. *)
val forbidden : ?reason:string -> unit -> 'a

(** [not_found ()] answers the current call "Not found" by raising {!Missing}. *)
val not_found : unit -> 'a

(** Raised by {!invalid} ([Fur.Invalid]): the call's input can't be taken as given. *)
exception Invalid of { field : string option; reason : string }

(** [invalid ?field reason] refuses the current call's input by raising {!Invalid}. *)
val invalid : ?field:string -> string -> 'a

(** The registrar the server installs (its real one bridges to [Reactive.handle]); a first-class
    polymorphic field so one install serves every method's types. *)
type registrar = { reg : 'a 'r. ('a, 'r) Method.t -> (invocation -> 'a -> 'r) -> unit }

(** [install r] makes [r] the live registrar (server boot). *)
val install : registrar -> unit

(** [method_ name ~args ~result ?stub ?server ()] declares a method and, when [~server] is given,
    registers its handler. Returns the [Method.t] — invoke it client-side with [Pulse.call]. *)
val method_ :
  string ->
  args:'a Sift.args ->
  result:'r Sift.t ->
  ?stub:(Method.sim_writes -> 'a -> unit) ->
  ?server:(invocation -> 'a -> 'r) ->
  unit ->
  ('a, 'r) Method.t
