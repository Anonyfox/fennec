(* The native I/O shell — the Eio HTTP/1.1 + WebSocket server. This interface is the whole public
   face: {!run} (the blocking multi-port, multi-domain acceptor over a compiled {!Host_router}
   table), the {!request_error} funnel with its two ready-made renderers, and {!read_request} (the
   request reader over the hand-crafted C head parser — exposed for the benchmark/tooling). All
   writing, WebSocket serving, TLS termination plumbing, and dispatch internals are private. *)

(** One parsed request head + body, as read off the wire (header keys in original case; lookups via
    {!Headers} are case-insensitive). *)
type parsed = {
  meth : string;
  target : string;
  version : string;  (** "HTTP/1.0" | "HTTP/1.1" | … *)
  headers : (string * string) list;
  body : string;
}

(** The outcome of reading one request off a connection. *)
type request_result =
  | Req of parsed
  | Conn_eof  (** clean end of stream — no (more) requests *)
  | Bad_request of string  (** malformed — answer 400 and close *)
  | Too_large of string  (** body/headers over a limit — answer 413 and close *)
  | Too_slow of string  (** the rest of it does not come — answer 408 and close *)

val read_request :
  continue:(unit -> unit) -> timeout:Eio.Time.Timeout.t -> Eio.Buf_read.t -> int array -> request_result
(** Read one request: the head via the zero-allocation C parser ({!Http_parse} — pass a scratch array
    from [Http_parse.make_out ()], reused across requests), then the body (Content-Length or chunked,
    smuggling-guarded). [continue] fires just before the body is read (Expect: 100-continue). Within
    [timeout] each of these has to come: the first byte, the rest of the head, and every 16 KB of the
    body — a fully-buffered/pipelined request arms no timer.
    Exposed for the {e paw_bench} parser benchmark and head-parsing tooling; {!run} is the server. *)

(** What went wrong with a request the app did not answer — the [~on_error] funnel. A custom renderer
    matches on this; {!default_on_error} (text) and {!json_on_error} (API JSON) are ready-made. *)
type request_error =
  | Handler_exception of exn * Http.request  (** a paw raised — render a 500 *)
  | Handler_timeout of Http.request  (** the opt-in [request_timeout] elapsed — render a 503 *)
  | No_route of Http.request  (** no endpoint answered and the path is declared for no method — 404 *)
  | Method_not_allowed of Http.request * Http.meth list
      (** the path exists for OTHER methods (they're listed) — render a 405; keep the [Allow] header *)

val default_on_error : request_error -> Http.response
(** Plain-text renderings (500 / 503 / 404 / 405 + [Allow]); handler exceptions also log one stderr line. *)

val json_on_error : request_error -> Http.response
(** The same, as [{"error", "status"}] JSON bodies — a drop-in [~on_error] for an API
    ([Paw.serve ~on_error:Paw.Server.json_on_error apps]). The 405 keeps its [Allow] header. *)

(** What a server tells when it listens. *)
type listening = {
  addresses : string list;
      (** each address with its port: ["127.0.0.1:4000"], or for all that there are of IPv4 and of IPv6 ["0.0.0.0:8080"] and
          ["[::]:8080"] *)
  plain : string list;  (** beside https, where plain HTTP is answered with the way to it *)
  urls : (string * string) list;
      (** (endpoint name, url) for each in development, where each has a port of its own. None in production: all share one there, and
          the host of a request says which it is for. *)
}

(** All of it in a sentence without its beginning and end, for a line at the start of an app: ["serving on 0.0.0.0:8080 and [::]:8080"]. *)
val in_words : listening -> string

val dev_urls : ?tls:bool -> Endpoint.t Host_router.t -> (string * string) list
(** The [urls] {!run} will announce in dev — each endpoint at its forced port (base+1+i, base from
    FENNEC_PORT or 4000) — known BEFORE the bind, so boot code (seeding, mailing a link) can resolve
    {!Url.absolute} to the ports the server is about to listen on. [[]] for an impossible port plan
    ({!run} reports that one). *)

val main : (Eio_unix.Stdenv.base -> 'a) -> 'a
(** As [Eio_main.run], for a program that {!run}s a server: each connection is an open file, and it asks the
    system for enough of them. That has to come before the event loop begins. {!Paw.serve} does it by itself.
    {[ Server.main (fun env -> Server.run ~env router) ]} *)

val run :
  ?timeout:float ->
  ?request_timeout:float ->
  ?grace:float ->
  ?max_conns:int ->
  ?parallelism:int ->
  ?dev:bool ->
  ?https:Https.t ->
  ?on_error:(request_error -> Http.response) ->
  ?on_access:(Access.t -> unit) ->
  ?on_listen:(listening -> unit) ->
  env:Eio_unix.Stdenv.base ->
  Endpoint.t Host_router.t ->
  (unit, [ `Bad_plan of string | `Port_in_use of int ]) result
(** Run a {!Host_router} table, blocking until SIGINT/SIGTERM (graceful: stop accepting, let the
    requests being answered finish, then close idle keep-alive connections and websockets — their
    clients reconnect to the next process; see {!Drain}). Prod: ONE routed port at every address of
    the machine, worker domains per core. Dev: the routed gateway + one forced convenience port per
    endpoint, for this machine only. [FENNEC_HOST] and [FENNEC_PORT] say where else, see {!Listener}.
    Route tables compile ONCE here, never per request. Method-aware misses (405 + [Allow],
    auto-OPTIONS) are computed only after every endpoint declines — off the hot path.

    {b What a client may do.} No client can hold its place by being slow on purpose, and none loses it
    for a bad connection, since what counts is that it goes on. Within [timeout] the TLS handshake has
    to be done, the next request has to begin, and then its head has to be complete; of a body 16 KB
    have to come in each [timeout], and of an answer something has to be taken in two of them — whatever
    the size, so a phone may take an hour for a large file. A head has at most 64 KB and a body 8 MB. Websockets
    have limits of their own, see {!Ws_channel}. Whoever does not keep to this is answered with 408 or
    413, or is let go. What an answer waits for by itself has no limit but [request_timeout].

    {b Open files.} Each connection is one. When the process has as many as it may, nobody new is let in
    until some are closed, which is told on stderr. {!main} asks the system for enough of them.

    @param timeout          how long to wait for a client that does not go on, seconds (default 30) —
                            arms only when the read actually blocks.
    @param request_timeout  per-request handler deadline, seconds; [<= 0] (default) = OFF — a
                            per-request Eio timer is costly, so the deadline is opt-in.
    @param grace            on SIGINT/SIGTERM, how long requests being answered may still run before
                            the server closes their connections, seconds (default 10).
    @param max_conns        so many connections at a time (default 10_000), websockets and idle ones too.
                            Who comes when all are taken waits in the system's queue.
    @param parallelism      worker domains; auto (1 in dev, all cores in prod) or FENNEC_PARALLELISM.
    @param dev              dev mode; default from the build/env ({!Dev_proto.is_dev}).
    @param https            where its certificate comes from, see {!Https}; absent = plain HTTP. In production
                            port 80 is open beside it ([FENNEC_HTTP_PORT] sets another one), and whoever
                            comes there is sent on.
    @param on_error         render a {!request_error}; default {!default_on_error}.
    @param on_access        called once per finished request with its {!Access.t} (final status,
                            µs duration, post-gzip bytes). ZERO-COST when absent: with no sink, the
                            event is never built.
    @param on_listen        called when it listens, with what there is to tell. *)
