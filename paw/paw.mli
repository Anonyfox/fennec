(** Paw — a small, complete HTTP toolkit for OCaml on Eio. No cohttp, no Lwt.

    {2 One primitive}

    A {b paw} is a [Conn.t -> Conn.t]: given a connection it either {e answers} the request or
    {e declines} (passing it through untouched). Routes, middleware, static serving, the websocket
    upgrade — every piece is a paw. Compose them with {!seq}; the first to answer wins and the rest
    are skipped. {!run} drives a pipeline in memory (handy for tests); {!Server.run} drives it over a
    real Eio socket.

    {[
      let app =
        Paw.endpoint ()
        |> Paw.use (Paw.Logger.make ())
        |> Paw.get "/" (fun c -> c |> Paw.html "<h1>hello</h1>")
        |> Paw.get "/users/:id" (fun c ->
               c |> Paw.text ("user " ^ Paw.segment c "id"))

      let () = Paw.serve [ app ]
    ]}

    {2 How it's organized}

    This module is the {e entire} public surface — you only ever open [Paw]. The implementation is
    split by concern into folders so it stays easy to find: [http/] (the vocabulary), [conn/] (the
    carrier), [pipeline/] (the algebra + routing), [routing/] (virtual hosts), [middleware/] (the
    battery), [ws/] (websockets), [server/] (the Eio runtime), [tls/] (HTTPS/ACME), [dev/]. It
    depends on no other fennec library. *)

(** {1 The pipeline primitive}

    A paw is [type t = Conn.t -> Conn.t]; compose with {!seq} (the first to answer wins). {!run}
    drives a pipeline to a response in memory (for tests); {!serve} / {!Server.run} drive it over a
    socket. The verbs that build apps ({!get}/{!use}/…) are below; the raw route-as-paw forms are
    under {!Route}. *)
type t = Conn.t -> Conn.t

(** Compose paws left-to-right; the first to answer wins, the rest are skipped. *)
val seq : t list -> t

(** The identity paw — declines everything (the unit of {!seq}). *)
val pass : t

(** [under prefixes paw] runs [paw] only for requests whose path is one of [prefixes] or below it
    (segment boundaries: ["/admin"] covers [/admin] and [/admin/x], never [/administrator]); every
    other request passes through untouched. No way to write a path passes it by: [//admin/x] and
    [/%61dmin/x] are [/admin/x] for it as for the routes, see {!Conn.path}. Scope a session + CSRF to the
    private screens so public
    pages carry no cookie:
    {[
      |> Paw.use (Paw.under [ "/admin"; "/account" ] (Paw.seq [ Paw.Session.make (); Paw.Csrf.make () ]))
    ]} *)
val under : string list -> t -> t

(** [except prefixes paw] — the dual of {!under}: run [paw] for every request EXCEPT those at or below
    one of [prefixes] (same segment-boundary rule). Guard a whole endpoint but its ways in:
    {[
      |> Paw.use (Paw.except [ "/login"; "/signup"; "/invite" ] (Accounts.require_user ~redirect:"/login" ()))
    ]} *)
val except : string list -> t -> t

(** Run a pipeline to a response — an unanswered conn becomes a 404. Handy for pure tests. *)
val run : t -> Http.request -> Http.response

(** Run a pipeline over a request, returning the final conn (e.g. to inspect a websocket upgrade). *)
val run_conn : t -> Http.request -> Conn.t

(** A paw from a [request -> response option] (e.g. static files): answers on [Some], else declines. *)
val fallthrough : (Http.request -> Http.response option) -> t

(** {1 Route-as-paw primitives}

    Build a single self-contained route — a paw that answers one method+path and declines otherwise —
    for mounting (via {!use}) or composing. An app reaches for the {!Endpoint} verbs ({!get}/{!post}/…);
    these are for reusable, mountable routes (what the accounts paws emit). *)
module Route : sig
  (** A route on an explicit method. The pattern may contain [:name] / trailing [*rest] captures. *)
  val on : Http.meth -> string -> t -> t

  (** A GET route. *)
  val get : string -> t -> t

  (** A POST route. *)
  val post : string -> t -> t

  (** A PUT route. *)
  val put : string -> t -> t

  (** A DELETE route. *)
  val delete : string -> t -> t

  (** A PATCH route. *)
  val patch : string -> t -> t
end

(** {1 Serve — the one-call entry point}

    [serve endpoints] builds a {!Host_router} from [endpoints] and runs it over Eio, owning the event
    loop (the [app.listen] of Paw).

    HTTPS needs one argument: [?tls] is a certificate of your own ({!Tls_termination}, also several, of
    which each visitor gets the one for the name that is asked for), and [?acme] orders them from Let's
    Encrypt for the hosts of the endpoints and keeps them up ({!Acme}). With either one a server in
    production serves https at port 443, and at port 80 sends everybody on to it.

    It listens at every address of the machine in production, IPv4 and IPv6, and in development for
    this machine only; [FENNEC_HOST] sets another address. The port comes from [FENNEC_PORT], else in
    production from [PORT], else it is 80, or 443 with a certificate, and 4000 in development;
    [FENNEC_HTTP_PORT] sets the one that sends visitors on. A line on stderr says where it listens,
    unless [?on_listen] does something else with that.

    A clashing route table, a busy port or an address that is none prints a message and exits. For finer
    control — your own Eio env, a prebuilt router — use {!Host_router.build} + {!Server.run}. *)
val serve :
  ?tls:Tls_termination.t ->
  ?acme:Acme.config ->
  ?on_error:(Server.request_error -> Http.response) ->
  ?on_listen:(Server.listening -> unit) ->
  Endpoint.t list ->
  unit

(** A ready-made [~on_error] for {!serve} that renders framework errors (404/405/500/503) as
    [{"error":…,"status":…}] JSON instead of plain text — for an API:
    [Paw.serve ~on_error:Paw.json_errors apps]. The plain-text default needs no wiring. *)
val json_errors : Server.request_error -> Http.response

(** {1 The connection} *)

(** The per-request carrier: the parsed request, the response being built, path params, and typed
    request-scoped state. Every paw reads and writes through a {!Conn.t}. *)
module Conn = Conn

(** Typed, request-scoped key/value state threaded along a pipeline (e.g. the request id from
    {!Request_id}, the signed-in user). *)
module Assigns = Assigns

(** {1 Handler shortcuts}

    The verbs reached for in nearly every paw, lifted to [Paw.] from {!Conn}. {b Reads} pull a value
    out (conn-first); {b writes} thread the connection through (conn-{e last}), so a handler reads
    once, then pipes the response — Elixir/Plug style:

    {[
      let create c =
        let title = Option.value (Paw.param c "title") ~default:"" in
        c |> Paw.set_status 201 |> Paw.set_cookie "sid" sid |> Paw.json (encode title)
    ]}

    Reach for {!Conn} directly for the long tail (files, streaming, raw header lists, …). *)

(** Reads — point-free aliases of {!Conn}; go-to-definition and stack traces land there. [param]
    checks path, then query, then form body; [segment c "slug"] is the matched route's [:slug] as a
    plain string; [bearer] the [Authorization: Bearer] token; [file]/[files] read uploaded multipart
    parts. *)
include module type of struct
  let param = Conn.param
  let segment = Conn.segment
  let bearer = Conn.bearer
  let query = Conn.query
  let cookie = Conn.cookie
  let header = Conn.req_header
  let body_param = Conn.body_param
  let file = Conn.file
  let files = Conn.files
end

(** Set the status code of the response. The answer that follows has it: [c |> Paw.set_status 201 |> Paw.json body]. Alone it
    answers with an empty body. *)
val set_status : int -> Conn.t -> Conn.t

(** Add a response header. *)
val set_header : string -> string -> Conn.t -> Conn.t

(** Set a response cookie ([http_only] + [SameSite=Lax] by default); see {!Conn.set_cookie}. *)
val set_cookie :
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?expires:float ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:Cookie.same_site ->
  string ->
  string ->
  Conn.t ->
  Conn.t

(** Expire a response cookie. *)
val delete_cookie : ?path:string -> ?domain:string -> string -> Conn.t -> Conn.t

(** Answer with a ready-made {!Http.response}. *)
val respond : Http.response -> Conn.t -> Conn.t

(** Send an HTML response body — the handler's answer. *)
val html : ?status:int -> ?headers:(string * string) list -> string -> Conn.t -> Conn.t

(** Send a JSON response body — the handler's answer (you supply the already-encoded string). *)
val json : ?status:int -> ?headers:(string * string) list -> string -> Conn.t -> Conn.t

(** Send a plain-text response body — the handler's answer. *)
val text : ?status:int -> ?headers:(string * string) list -> string -> Conn.t -> Conn.t

(** Send a body of any other type — the handler's answer:
    [Paw.send ~content_type:"application/rss+xml; charset=utf-8" xml], an image, a calendar file. *)
val send : ?status:int -> ?headers:(string * string) list -> content_type:string -> string -> Conn.t -> Conn.t

(** Answer with a redirect to a URL: by default 303 after a POST (or any unsafe method), 302 after a GET. *)
val redirect : ?status:int -> string -> Conn.t -> Conn.t

(** Stream a file from disk as the response. [download:name] serves it as a saved attachment. *)
val send_file : ?content_type:string -> ?download:string -> path:string -> Conn.t -> Conn.t

(** Serve bytes as a download: answer with in-memory bytes as a downloadable attachment — a generated
    CSV / PDF / export, or a stored file read back. The filename is sanitized (no header injection). *)
val download : ?content_type:string -> filename:string -> string -> Conn.t -> Conn.t

(** Answer with a Server-Sent Events stream. [push data] sends a [data] event (optionally [~event]
    named, [~id]'d, with a [~retry] hint); the producer loops, pushing as events occur, and is cancelled when
    the browser goes away. When nothing happens a comment keeps the connection open. For full control drop to
    {!Sse.stream}.

    {[ let live c = c |> Paw.sse (fun ~push -> Stream.iter (fun e -> push ~event:"msg" e) feed) ]} *)
val sse : (push:(?event:string -> ?id:string -> ?retry:int -> string -> unit) -> unit) -> Conn.t -> Conn.t

(** {1 The endpoint — flat-pipe app assembly}

    Start with {!endpoint} and pipe middleware and routes onto it, one per line; hand the result(s) to
    {!serve}. These are {!Endpoint} verbs lifted to [Paw.] — the endpoint is the last argument, so they
    chain with [|>]; the only nesting is the handler, the one [fun c -> …] that genuinely is nested.

    {[
      let app =
        Paw.endpoint ~name:"api" ~hosts:[ "api.example.com" ]
        |> Paw.use (Paw.Logger.make ())
        |> Paw.use_matched (Paw.Rate_limit.make ())          (* only on a matched route, not 404s *)
        |> Paw.get "/health" (fun c -> c |> Paw.json {|{"ok":true}|})
        |> Paw.post "/users" create

      let () = Paw.serve [ app ]
    ]} *)

(** An empty endpoint to pipe onto. [~name] labels it (host routing + logs); [~hosts] is the Host
    patterns it answers ([["*"]] catch-all by default). *)
val endpoint : ?name:string -> ?hosts:string list -> unit -> Endpoint.t

(** Add always-run middleware (runs on every request, including 404s). *)
val use : t -> Endpoint.t -> Endpoint.t

(** Add matched-only middleware (the place for auth and rate limiting): it runs once a route matches, before the
    route's handler and in place of it when it answers, so misses still 404. See {!Endpoint.use_matched}. *)
val use_matched : t -> Endpoint.t -> Endpoint.t

(** Add an always-run paw at the {e front} of the pipeline. *)
val prepend : t -> Endpoint.t -> Endpoint.t

(** Add several always-run paws at once. *)
val pipe : t list -> Endpoint.t -> Endpoint.t

(** Add several matched-only paws at once. *)
val pipe_matched : t list -> Endpoint.t -> Endpoint.t

(** Route a GET matching [pattern] to a handler ([:name] captures a segment, a trailing [*rest] the
    tail — read them back with {!segment}). [?doc] says what it is for ({!describe}). *)
val get : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** Route a POST. *)
val post : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** Route a PUT. *)
val put : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** Route a DELETE. *)
val delete : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** Route a PATCH. *)
val patch : ?doc:string -> string -> t -> Endpoint.t -> Endpoint.t

(** [describe "/v1" (fun routes c -> …)] — a GET route answering with the endpoint's own declared
    routes ({!Endpoint.route_info}: method, pattern, [?doc]): a self-documenting API built from the
    table it serves, so the description never drifts from the routes. *)
val describe : ?doc:string -> string -> (Endpoint.route_info list -> t) -> Endpoint.t -> Endpoint.t

(** Register GET+POST for [pattern] to one handler (a form: render on GET, accept on POST). *)
val form : string -> t -> Endpoint.t -> Endpoint.t

(** Mount a sub-app (an SSR renderer) under [?at] (default ["/"]). [None] says that a target is none of its
    pages, and [Some page] that it is one: [page ()] renders it, after whoever guards the endpoint has let the
    request in, and gives its HTTP status with it (so an unmatched SSR route can return a real 404, not a
    soft-404).
    {[
      Paw.app (function "/" -> Some (fun () -> `Html (200, "<h1>home</h1>")) | _ -> None)
    ]}
    [target] is the request path plus [?query] (still encoded) when there is one — what an isomorphic
    renderer needs to read search params during SSR; a renderer keyed by path alone splits at ['?']. *)
val app : ?at:string -> (string -> Endpoint.page option) -> Endpoint.t -> Endpoint.t

(** {1 HTTP vocabulary}

    Pure types and codecs — no I/O — so they are equally usable off the server. *)

(** Requests, responses, methods, and status codes. *)
module Http = Http

(** A case-insensitive header collection. *)
module Headers = Headers

(** [Cookie] / [Set-Cookie] parsing and serialization. *)
module Cookie = Cookie

(** Filename → content-type lookup. *)
module Mime = Mime

(** [multipart/form-data] parsing (file uploads). *)
module Multipart = Multipart

(** CSV (RFC 4180): read an uploaded spreadsheet by header name with line numbers, write an export. *)
module Csv = Csv

(** RFC 1123 / asctime HTTP date formatting and parsing. *)
module Http_date = Http_date

(** Caching, conditional-request, and range semantics (ETag, [If-*], 304/206/416). *)
module Http_semantics = Http_semantics

(** The zero-copy request-HEAD parser — paw's one hand-crafted C hot path. {!Server.read_request} is
    its consumer; exposed for the parser benchmark and head-parsing tooling. *)
module Http_parse = Http_parse

(** {1 The Eio runtime} *)

(** The HTTP/1.1 + WebSocket acceptor. {!Server.run} serves a {!Host_router} over Eio with
    keep-alive, response streaming, per-request deadlines, and optional in-process TLS. *)
module Server = Server

(** Response finalization — applied to every response by {!Server}, automatically: compress responses
    (gzip/deflate content-encoding negotiation), strong ETag + 304, [Date], [Content-Length], HEAD.
    Nothing to configure; exposed for custom drivers. *)
module Responder = Responder

(** gzip / deflate (real zlib), for [Content-Encoding] and websocket permessage-deflate. *)
module Gzip = Gzip

(** Deterministic dev port allocation from a base port (gateway + one port per endpoint). *)
module Port_plan = Port_plan

(** At which address a server listens: every one of the machine in production, only this machine's own
    one in development, or what [FENNEC_HOST] says. *)
module Listener = Listener

(** {1 Routing & virtual hosts} *)

(** A named app: a route table plus a two-phase paw pipeline (an always-run phase and a
    matched-only phase, so middleware like auth fires only on real routes, not on 404s). *)
module Endpoint = Endpoint

(** A validated Host-header → endpoint table; reports all routing conflicts up front. *)
module Host_router = Host_router

(** A single Host pattern: exact hostname, [*.]wildcard suffix, or catch-all. *)
module Host_pattern = Host_pattern

(** The app's absolute URLs per endpoint ([Meteor.absoluteUrl]): [Url.absolute ~endpoint:"admin" "/x"] —
    the real dev port under [fennec dev], the public host in production. *)
module Url = Url

(** [/sitemap.xml] for search engines: [Sitemap.serve (fun () -> [ Sitemap.page "/"; … ])] — absolute,
    escaped, dated, live per request. *)
module Sitemap = Sitemap

(** {1 Middleware battery}

    Prebuilt paws — the lego blocks. Each module's [make] returns a plain {!t}, so they drop into any
    {!seq} or {!Endpoint}. They are allocation-lean by construction (header paws build their
    before-send hook once at [make]; guards decline in O(1)), so mounting a stack costs almost nothing
    per request.

    On a miss the server is already HTTP-correct without any paw: a path that exists for other methods
    returns [405] with an [Allow] header (not a blanket 404), and an [OPTIONS] probe with no explicit
    handler is auto-answered [204] + [Allow] (an explicit [OPTIONS] route or {!Cors} still wins). *)

(** {2 Sessions & security} *)

(** Signed-cookie (or server-side) sessions, HttpOnly + SameSite by default. *)
module Session = Session

(** The app's one signing secret ([FENNEC_SECRET]; required in production) and per-purpose keys
    derived from it — the default secret of {!Session} and {!Csrf}. *)
module Secret = Secret

(** Protect every POST against CSRF: [Paw.Csrf.make ()] refuses an unsafe request without the
    session's signed, BREACH-masked token. *)
module Csrf = Csrf

(** Cross-Origin Resource Sharing, including preflight. *)
module Cors = Cors

(** Conservative security headers (CSP, HSTS, [X-Content-Type-Options], …). *)
module Security_headers = Security_headers

(** Redirect plain HTTP to HTTPS (whoever came over HTTPS, also to a proxy in front, passes: {!Conn.over_https}). *)
module Force_https = Force_https

(** {2 Authentication} *)

(** HTTP Basic authentication. *)
module Basic_auth = Basic_auth

(** HTTP Bearer-token authentication — [401] + [WWW-Authenticate: Bearer] when the token is missing
    or rejected by your [verify]. *)
module Bearer_auth = Bearer_auth

(** Verify the HMAC signature on an inbound webhook (GitHub/Slack/generic) before trusting its body —
    a constant-time {!Webhook.verify} for custom schemes, and a drop-in {!Webhook.guard} paw. *)
module Webhook = Webhook

(** {2 Traffic shaping & limits} *)

(** Token-bucket rate limiting, keyed by any function of the connection. *)
module Rate_limit = Rate_limit

(** Reject a request whose body exceeds a byte cap with [413 Payload Too Large]. *)
module Body_limit = Body_limit

(** {2 Observability} *)

(** The structured per-request access event — the shared vocabulary the logger, the metrics callback,
    and the dev wire all speak. Captured once by the server (see [Server.run ~on_access]) with the
    final status + post-gzip byte count + microsecond duration. *)
module Access = Access

(** Log every request: one line per response — env-aware, multi-format (pretty / JSON / logfmt /
    Apache). Coloured on a TTY in pretty mode. *)
module Logger = Logger

(** A correlation id per request (from [X-Request-Id] or freshly minted), stored in {!Assigns}. *)
module Request_id = Request_id

(** Per-request timing handed to a reporter callback. *)
module Metrics = Metrics

(** Stamp the request's processing time onto the response as a [Server-Timing] header (and optionally
    [X-Response-Time]) — the client-visible companion to {!Logger} / {!Metrics}. *)
module Response_time = Response_time

(** {2 Request hygiene} — normalize the request before it reaches a route *)

(** Let an HTML form spoof PUT/PATCH/DELETE via a [_method] field or override header. *)
module Method_override = Method_override

(** Send whoever writes a path with too many slashes on to the one that is meant ([/foo/ → /foo]), with a [308]
    (method/body-preserving) redirect, so that each page has one address for caches and search engines. *)
module Normalize_path = Normalize_path

(** Behind a reverse proxy / load balancer, recover the real client IP and scheme from
    [X-Forwarded-For] / [X-Forwarded-Proto] — but only when the connecting peer is trusted, so they
    cannot be forged. Sets {!Conn.remote_ip} / {!Conn.scheme} for every downstream paw. *)
module Trusted_proxy = Trusted_proxy

(** Content negotiation: [406 Not Acceptable] unless the request's [Accept] header accepts one of the
    media types the endpoint serves (Plug's [:accepts]). *)
module Accepts = Accepts

(** Allow or deny a request by client IP — addresses and ranges of IPv4 and IPv6. Pairs with {!Trusted_proxy} to
    filter the real client behind a proxy; for admin/internal endpoints and sender-pinned webhooks. *)
module Ip_filter = Ip_filter

(** What a client's address says, for rules and limits of your own: whether it is in a range, and whom it counts as. *)
module Ip = Ip

(** {2 Response shaping & assets} *)

(** Static file serving from disk or an embedded map — path-traversal-safe, with ETag/304/range. *)
module Static = Static

(** Set a [Cache-Control] directive on answered responses (unless the handler set its own). *)
module Cache_control = Cache_control

(** Add fixed response headers — each only if absent, so a handler's own value wins. *)
module Set_header = Set_header

(** Give error responses a body when the handler left it empty (a bare [set_status 4xx/5xx]) — default
    ["<code> <reason>"] text, or branded HTML/JSON pages. *)
module Status_pages = Status_pages

(** {2 Operations} *)

(** A liveness / readiness probe endpoint (GET/HEAD [/healthz] by default). *)
module Health = Health

(** {1 Server-Sent Events} *)

(** A long-lived [text/event-stream] response that pushes events to the browser's [EventSource] — live
    updates without websockets. Formats the wire protocol and sets the headers over {!Conn.send_chunked}. *)
module Sse = Sse

(** {1 WebSockets} (RFC 6455) *)

(** The frame reader/writer (fragmentation, ping/pong, close, permessage-deflate). *)
module Ws = Ws

(** The upgrade paw: answer a path by handing the caller a {!Ws_channel.t}. *)
module Websocket = Websocket

(** The bidirectional channel a websocket handler reads and writes. *)
module Ws_channel = Ws_channel

(** {1 TLS & automatic HTTPS} *)

(** In-process TLS termination from a cert chain + key, with SNI selection for multi-tenant hosts. *)
module Tls_termination = Tls_termination

(** The name that a client wants, from the first thing it says with TLS. *)
module Sni = Sni

(** Where the certificate of a server comes from, for {!Server.run}. *)
module Https = Https

(** Where automatic HTTPS keeps its account and its certificates: files, or a place of your own. *)
module Cert_store = Cert_store

(** Automatic HTTPS: certificates of Let's Encrypt for the hosts of the endpoints, ordered and renewed while the server runs, for
    wildcards and for the domains of customers too. *)
module Acme = Acme

(** Call another server over HTTP: an external API, a webhook, another service, the provider of a sign-in. One that does not
    answer runs into a timeout. *)
module Https_client = Https_client

(** A connection to another server, for a protocol of your own. *)
module Dial = Dial

(** One order of a certificate, which {!Acme} makes when there is a need. *)
module Acme_client = Acme_client

(** {1 Dev} *)

(** The livereload relay + HTML script injector (dev only) — the framework wires it into every
    endpoint and relays the CLI's change signals via [broadcast]. *)
module Livereload = Livereload

(** The CLI⇄server dev control wire — env-var names and the stderr line formats the dev runner
    parses. (The dev-wire feature-flag plumbing is library-private.) *)
module Dev_proto = Dev_proto
