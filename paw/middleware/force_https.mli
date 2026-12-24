(** Force HTTPS — redirects plain-http requests to https. Whoever came over https, to this server
    or to a proxy in front of it, passes ({!Conn.over_https}).

    {[
      Endpoint.pipe [ Force_https.make ~hsts:31536000 () ]
    ]} *)

(** Build the force-https paw. [status] (default 308 — permanent and method/body preserving,
    so a redirected POST is not silently turned into a GET) is the redirect status. [hsts],
    if given, is a [Strict-Transport-Security] max-age (seconds) emitted on already-secure
    responses (with [includeSubDomains]) so the browser upgrades future requests itself. *)
val make : ?status:int -> ?hsts:int -> unit -> Pipeline.t
