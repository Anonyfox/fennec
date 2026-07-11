(** A minimal outbound HTTP(S) client — born for the ACME flow, and the server-side client for any
    outbound call a service makes (webhook deliveries, internal hops; the hunt HTTP client is
    test-only — the prod-lean guard forbids it in a server binary). One request per connection
    ([Connection: close]) over the same tls-eio + x509 + ca-certs the server already links.
    [https://] verifies the peer against the OS trust store; [http://] is the plain-TCP form for
    loopback/internal consumers.

    {[
      let resp =
        Https_client.request ~net ~meth:"POST" ~headers:[ ("Content-Type", "application/jose+json") ]
          ~body "https://acme-v02.api.letsencrypt.org/acme/new-order"
      in
      let nonce = Https_client.header_get resp.headers "Replay-Nonce"
    ]} *)

(** An HTTP response: status code, headers (as received, order-preserving), and body. *)
type response = { status : int; headers : (string * string) list; body : string }

(** [header_get headers name] — the first header named [name] (case-insensitive). *)
val header_get : (string * string) list -> string -> string option

(** [request ~net ?authenticator ~meth ?headers ?body url] performs one HTTP(S) request. [url] is
    [https://host[:port]/path] (TLS, peer-verified) or [http://host[:port]/path] (plain TCP).
    [authenticator] defaults to the OS trust store (via ca-certs); a test against a local ACME
    server (pebble) passes its own. @raise Failure on a malformed URL, resolution failure, or TLS
    error. *)
val request :
  net:_ Eio.Net.t ->
  ?authenticator:X509.Authenticator.t ->
  meth:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  response
