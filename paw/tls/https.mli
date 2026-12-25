(** Where the certificate of a server comes from. {!Paw.serve} chooses by itself, from [~tls] and [~acme]; this is for a program that
    has its own event loop and calls {!Server.run}.

    {[
      Server.main @@ fun env ->
      match Https.choose ~dev:false ~net:env#net ~clock:env#clock ~acme:(Acme.auto ()) endpoints with
      | Error why -> prerr_endline why
      | Ok https -> ignore (Server.run ?https ~env router)
    ]} *)

(** How a connection gets its certificate. *)
type t

(** With a certificate that is asked for at each connection, with the name that the client wants, so that it can be another one from one
    moment to the next. A connection with [None] is closed.

    {[ let https = Https.from (fun _ -> Some (Tls_termination.of_files ~cert ~key)) ]} *)
val from : (string option -> Tls.Config.server option) -> t

(** With [~acme] certificates that are ordered, in production or with [FENNEC_ACME=1]. Else [~tls]. Else none, which is plain HTTP;
    but with [FENNEC_DEV_TLS=1] in development one that nobody trusts, for trying out what only happens with https. An [Error] is a
    sentence that says what is missing. *)
val choose :
  dev:bool ->
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?tls:Tls_termination.t ->
  ?acme:Acme.config ->
  Endpoint.t list ->
  (t option, string) result

(**/**)

(* for {!Server} *)

val certificate : t -> string option -> Tls.Config.server option

(* to be called once the ports are open; it looks after the certificates until the switch ends *)
val keep : sw:Eio.Switch.t -> t -> unit

(* where plain HTTP is to be answered beside [https], if anywhere *)
val plain_port : t -> dev:bool -> https:int -> (int option, string) result

(* and with what: the proofs for an authority, and for all others where https is *)
val answer_plain : t -> plain:int -> https:int -> Pipeline.t
val tell : string -> unit
