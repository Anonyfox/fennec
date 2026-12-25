(** The life of certificates that an authority gives for a while: they are ordered, kept, served, and ordered anew when a third of their
    time is left, be it ninety days or six. Nothing has to begin anew for that.

    Each name has one of its own. An order that fails is made again after half a minute, then after twice as long each time, up to an
    hour, and never so often that the authority refuses to look at the name. Of several processes that share a store one orders, and
    all have it.

    This knows neither the network nor a clock: {!Acme} gives it both. *)

(** All that one process has of them, and its orders. *)
type t

(** What the store has is there at once.
    @param tell gets a sentence about each thing that happens, for the log
    @param order gives the private key and the certificate in PEM. Meanwhile it calls [show] with what {!proof} has to give.
    @param on_demand says of a name that is not among these whether to order a certificate when somebody comes for it *)
val make :
  now:(unit -> float) ->
  sleep:(float -> unit) ->
  tell:(string -> unit) ->
  store:Cert_store.t ->
  order:(show:(string -> unit) -> string -> (string, Acme_client.failure) result) ->
  ?on_demand:(string -> bool) ->
  string list ->
  t

(** Looks after all of them, in fibers that end with this switch. Whoever asks for a proof has to be able to get an answer by then. *)
val keep : sw:Eio.Switch.t -> t -> unit

(** For a connection of somebody who wants this name. Who wants none, or one that nobody knows here, gets the one for the first name.
    While one is being ordered this waits for it. [None] when there is none. Every domain may call it. *)
val certificate : t -> string option -> Tls.Config.server option

(** What the authority wants to see at [http://HOST/.well-known/acme-challenge/TOKEN] while a certificate for that host is ordered, by
    this process or by another one with the same store. *)
val proof : t -> host:string -> token:string -> string option
