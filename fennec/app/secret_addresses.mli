(** Addresses with a secret in them: whoever has the one of [invite/token_.mlx] can accept the invitation. A log has [/invite/:token] instead. A part
    is a secret by its name: [token], [secret], [password], [api_key], or one that ends like that, as [reset_token]. *)

(** These are addresses of an endpoint, as patterns. *)
val among : string list -> unit

(** Those with a secret in them, as {!Paw.Server.run} takes them. *)
val all : unit -> string list
