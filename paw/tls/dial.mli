(** A connection to another server, for a protocol that there is no client for here. ({!Https_client} stands on it, and the mail.)

    {[
      (* what a mail server says about itself *)
      let greeting ~net host =
        Dial.connect ~net ~host ~port:465 @@ fun server ->
        let server = Dial.secure server in
        Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:1000 (Dial.flow server))
    ]}

    No server can hold up its caller for ever: it has thirty seconds to answer the call, and as long whenever it stands still. Not how
    long all of it takes counts, but that it goes on, for a large file over a bad line may need an hour. Who wants a limit for all of
    it puts [Eio.Time.with_timeout] around it.

    Whatever goes wrong is a [Failure] with a sentence that names the server, for a log or for whoever runs it:
    {v
print.example.com:9100 cannot be reached: nobody listens there
print.example.com:9100 has sent nothing for 30 s
example.com:443 has a certificate that is not accepted: …
    v} *)

(** A server that has answered. *)
type t

(** [connect ~net ~host ~port use] calls the server and gives it to [use]; when [use] is through, or has raised, the connection is
    closed. [host] is a name or an address; of several addresses the first that answers is taken. [patience] is how many seconds the
    server may take to answer the call, and to go on whenever it stands still (30). [net] is [Fennec.net ()] in an app. *)
val connect : net:_ Eio.Net.t -> ?patience:float -> host:string -> port:int -> (t -> 'a) -> 'a

(** What to read from, and to write to. *)
val flow : t -> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(** [secure server] goes on with TLS: at once, or when both sides have agreed on it (STARTTLS). The certificate has to be one for the
    host that was called, by an authority that this machine trusts. Another [authenticator] is for the server of a test, or for one
    with an authority of its own. *)
val secure : ?authenticator:X509.Authenticator.t -> t -> t

(** [fail server "does not take the mail: %s" why] raises the [Failure] of a server that keeps to the connection but not to what was
    agreed upon, with its name in front. *)
val fail : t -> ('a, unit, string, 'b) format4 -> 'a
