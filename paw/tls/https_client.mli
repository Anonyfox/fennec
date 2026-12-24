(** Call another server over HTTP: an external API, a webhook, another service, the provider of a sign-in.

    {[
      let rate ~net =
        let answer = Https_client.request ~net ~meth:"GET" "https://rates.example.com/v1/eur" in
        if answer.status <> 200 then failwith (Printf.sprintf "no rate today: %d" answer.status);
        Json.parse answer.body
    ]}

    Each call has a connection of its own ({!Dial}). With [https://] the certificate has to be one for the host, by an authority
    that this machine trusts; [http://] is plain, for a server on this machine or beside it.

    An answer is the whole answer, with whatever status: also a 404, a 500 or a redirect, which is not followed. What is none is a
    [Failure] with a sentence that names the server, and never what stands in the URL behind it, for that may be a secret:
    - a URL that leads nowhere, a server that cannot be reached, a certificate that is not accepted;
    - a timeout: a server that does not answer the call within [patience] (30 seconds), or stands still for so long. As long as it
      goes on there is no limit;
    - an answer that is cut off, that is longer than [at_most] (8 MB), or that is no HTTP.

    [Host] and [User-Agent] are sent unless [headers] has them; [Connection], [Content-Length] and [Transfer-Encoding] are always the
    client's own. A header with a line break in it is refused. *)

(** An HTTP response: status code, headers (as received, order-preserving), and body. *)
type response = { status : int; headers : (string * string) list; body : string }

(** [header_get headers name] — the first header named [name] (case-insensitive). *)
val header_get : (string * string) list -> string -> string option

(** [request ~net ~meth ?headers ?body url] sends a request to another server and waits for its answer. [net] is [Fennec.net ()] in
    an app. If the URL is one that a user has written, as that of a webhook, say [~public:true]: then only the internet is called,
    whatever name it has, and nothing in the network of the server or on its machine. [authenticator] is for the server of a test, or for one with an authority of its own. *)
val request :
  net:_ Eio.Net.t ->
  ?authenticator:X509.Authenticator.t ->
  ?patience:float ->
  ?public:bool ->
  ?at_most:int ->
  meth:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  response
