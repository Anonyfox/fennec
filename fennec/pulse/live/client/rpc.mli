(** RPC method declaration — the isomorphic seam behind [web/methods/]. {!method_} fuses a method's wire
    contract + optimistic stub + server handler in one place: decl + stub are isomorphic (client bundles
    AND server), the [~server] handler is server-only (registered through the {!install}ed seam, stripped
    from the client build by the fur ppx). A client calls the result with [Pulse.call]. *)

(** The context a server handler receives — an isomorphic mirror of the server's invocation. In a
    [web/methods/] file both the handler body and its [let%authorize] guard receive it as [inv]
    (Fennec's Meteor-style [this]): read the caller with {!user_id}, deny with {!forbidden}. *)
type invocation = {
  user_id : string option;
  remote_ip : string option;
  is_simulation : bool;
  set_user_id : string option -> unit;
}

(** The caller's authenticated user id, or [None] for an anonymous call — Meteor's [this.userId]. *)
val user_id : invocation -> string option

(** The caller's peer IP when the transport knows it ([None] off-connection). *)
val remote_ip : invocation -> string option

(** Raised by a handler (or its [let%authorize] guard) to DENY a call. The server turns it into a clean
    method error — code ["403"], [reason] carried through — that reaches the client, rather than a
    generic failure. *)
exception Forbidden of string

(** [forbidden ?reason ()] denies the current call by raising {!Forbidden}. *)
val forbidden : ?reason:string -> unit -> 'a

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
