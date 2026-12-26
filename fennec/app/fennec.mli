(** Fennec — the userland facade.

    Fennec owns the operational layer of a server app: the Eio entry point ({!serve}), the
    dev/prod web-root flip ({!static}, {!web_source}), concurrency helpers ({!parallel},
    {!both}), HTTPS config ({!Tls}/{!Acme}), and the framework batteries ({!Accounts}, {!Fur},
    {!Mail}, {!Sift}).

    The HTTP toolkit it builds on — the connection carrier, HTTP types, named endpoints, the
    paw primitive and middleware — is {!Paw}, used {e directly}: Fennec's dune [(re_export)]s
    [paw], so an app depends on [fennec] alone and writes [open Paw] to reach
    [Conn]/[Endpoint]/[Http]/[Cookie]/[Logger]/[Session]/… with no pass-through proxy.

    The framework's internals (dev-mode wiring, the CLI↔server protocol, livereload relay)
    are NOT exported here — they are implementation details of {!serve}.

    {[ let main =
         Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
         |> Paw.pipe [ Paw.Logger.make (); Paw.Security_headers.make (); Fennec.static ~name:"webroot" ~assets:Assets.lookup ]
         |> Fennec.apps [ Pages.Routes.main ]             (* all that is in web/apps/main/ *)

       let () = Fennec.serve [ main ]                     (* plain HTTP *)
       (* ~tls or ~acme for HTTPS; ~on_start for what comes first (publications, a dev seed) *) ]} *)

(** Accounts: the framework-native identity/session substrate. Password/email/OAuth/OIDC/SAML/
    passkey/MFA/org/SCIM batteries, passwordless route helpers, passkey JSON ceremonies, OIDC
    ID-token verification, Mongo-shaped persistence, and Meteor-shaped auth words live here.
    Fennec installs Accounts everywhere: HTTP/SSR requests get {!Accounts.user_id}, live/DDP
    sessions inherit that user id, and the built-in Accounts methods are registered automatically.
    With no login cookie, identity is simply [None]. *)
module Accounts = Fennec_accounts.Accounts

(** Send email — one [MAIL_URL] knob picks the transport ([smtp://] STARTTLS, [smtps://] implicit TLS,
    or — unset — logged to stdout in dev). Compose a {!Mail.t} with {!Mail.make} and {!Mail.send} it;
    {!Fennec.serve} boots the ambient transport. A send inside a workflow or reaction is delivered from
    the outbox once it commits, exactly once. In dev every delivered message also lands in the dev
    mailbox at [/_fennec/mailbox], zero wiring. *)
module Mail = Fennec_mail

(** The server's data layer — the live socket ([Pulse.serve_ddp]), the scheduler
    ([Pulse.Schedule]: [now], [as_of], [run_due]), stored files ([Pulse.Files]), transactions and the
    ambient caller. Server code names it once: [module Pulse = Fennec.Pulse]. (In a component, the
    isomorphic client [Pulse] — [status], [refused], [fields] — is already in scope.) *)
module Pulse = Fennec_pulse_app

(** An app that can be installed and works without a connection: its manifest and its service worker, made from what the app serves. *)
module Pwa = Fennec_pwa

(** Sift — the shape language: one codec per model drives validation, BSON/JSON, typed filters, and
    the [$jsonSchema] the database enforces (see [burrow.sift]). Re-exported so
    hand-written codecs and form/resource signatures need no second dep. *)
module Sift = Sift

(** {1 Fur — the presentation layer}

    One namespace ([open Fennec.Fur]) for everything that turns data into what a client sees:
    components & signals (live SPA, isomorphic core), and — for server-rendered HTML — the {!Fur.Handler}
    response side ([html]/[redirect]/[flash]) and the {!Fur.Form}/{!Fur.Action} typed-input side. A page of
    [web/apps/] with a [load] or a [submit] is made of these two ({!Fur.Handler.serve}, {!Fur.Form.serve}); an address for machines answers with
    {!Fur.Respond}. Includes the isomorphic Fur core, so [h]/[text]/[signal]/[to_html] are here too. *)
module Fur : sig
  (* the [struct include] idiom keeps [vnode]/[attr]/[signal] EQUAL to the core Fur types (a bare
     [module type of Fur] would re-abstract them and break interop with Handler/Form) *)
  include module type of struct include Fur end

  module Handler : module type of Fennec_web.Handler
  module Form : module type of Fennec_web.Form
  module Action : module type of Fennec_web.Action
  module Respond : module type of Fennec_web.Respond
end

(** {1 The apps of web/apps/} *)

module Document = Fennec_web.Document
module Web_app = Web_app

module Who = Who

(** Shows the apps of [web/apps/] at an endpoint, each below its [base]: [Paw.endpoint () |> Fennec.apps [ Pages.Routes.shop ]]. To add a second
    app, make its folder there with a [layout.mlx], and add its name to this list. [Routes] is made of the files.
    @param head more for the head of each page
    @param also further addresses of a page with a [load] or a [submit]: [~also:[ ("/hi/:name", "/greet") ]]. It is guarded and framed there as at its own,
      and [Fur.param "name"] says what stands in the address *)
val apps : ?head:string -> ?also:(string * string) list -> Web_app.t list -> Paw.Endpoint.t -> Paw.Endpoint.t

(** {1 Helpers} *)

(** Whether this process is for whoever works on the app: [fennec dev], a test, a program that still lies in dune's [_build]. A
    release is production, wherever it lies. [FENNEC_ENV] with [development] or [production] overrides that. *)
val is_dev : bool

(** [dev_only f e] applies the endpoint transform [f] only when {!is_dev}; in production [e] is returned
    untouched, so any routes [f] would add simply do not exist (no bundle served, no handler reachable).
    The clean dev-only mount for an app's own tooling, e.g. [... |> dev_only (Paw.get "/dev/fixtures" load)].
    (The framework's own dev tools need no mount: the dev MAILBOX — every mail delivered in development —
    is always at [/_fennec/mailbox] on each endpoint, with [/_fennec/mailbox/messages.json] for tests.) *)
val dev_only : (Paw.Endpoint.t -> Paw.Endpoint.t) -> Paw.Endpoint.t -> Paw.Endpoint.t

(** Where the files of an app come from: in development the folder that dune puts together, in production the program itself. *)
val web_source :
  name:string -> assets:(string -> string option) -> Paw.Static.source

(** A static-serving paw for an app's web root. In dev, assets are served [no-cache] (the
    browser revalidates via ETag); in prod, content-aware caching applies. *)
val static : name:string -> assets:(string -> string option) -> Paw.t

(** Pause the current fiber for [s] seconds on the server's clock — only that fiber waits, never the
    domain (a method rate-limiting a caller, a retry backoff). Works anywhere under {!serve}.
    @raise Failure before the runtime is up. *)
val sleep : float -> unit

(** The server's network capability, for outbound connections (a webhook delivery, an HTTP client)
    from a method, a workflow or an outbox handler — no capture-at-boot needed.
    @raise Failure before the runtime is up. *)
val net : unit -> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t

(** Run thunks concurrently (Eio fibers), returning results in order. *)
val parallel : (unit -> 'a) list -> 'a list

(** Run two thunks (of different types) concurrently. *)
val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b

(** {1 Error handling} *)

(** Request-scoped errors that flow through the unified error funnel. *)
type request_error = Paw.Request_error.t =
  | Handler_exception of exn * Paw.Http.request  (** a handler or middleware raised *)
  | Handler_timeout of Paw.Http.request  (** the per-request deadline expired *)
  | No_route of Paw.Http.request  (** no endpoint matched the Host header (and no ["*"] default) *)
  | Method_not_allowed of Paw.Http.request * Paw.Http.meth list
      (** the path exists but not for this method; carries the methods it does serve. The server
          renders [405] with an [Allow] header (and auto-answers [OPTIONS]) — override only the body. *)
  | Refused of int * Paw.Http.request
      (** its body cannot be taken: 413 for one that is too large, 408 for one that does not come, 400 for one that nobody can read *)

(** {1 HTTPS} *)

(** In-process TLS termination — load a certificate + key and pass it to {!serve} as [~tls] to serve
    HTTPS directly, no reverse proxy. *)
module Tls : sig
  (** A loaded server TLS configuration. *)
  type t = Paw.Tls_termination.t

  (** [of_files ~cert ~key] loads a PEM certificate chain + private key from the given file paths.
      @raise Failure on a malformed certificate, key, or configuration. *)
  val of_files : cert:string -> key:string -> t

  (** [of_pem ~cert ~key] is {!of_files} from in-memory PEM strings. *)
  val of_pem : cert:string -> key:string -> t
end

(** Set up HTTPS automatically: certificates of Let's Encrypt for the hosts that the endpoints name, ordered when the
    server begins and anew in good time, while it runs.

    {[
      let web = Paw.endpoint ~hosts:[ "example.com"; "www.example.com" ] () in
      Fennec.serve ~acme:(Acme.auto ()) [ web ]
    ]}

    The names have to lead to this machine, and it has to be reached from the internet at the ports 80 and 443. In
    development nothing is ordered, and the app has plain HTTP. {!Paw.Acme} says what else there is to know. *)
module Acme : sig
  (** What an app says about it. *)
  type config = Paw.Acme.config

  (** What sets and removes a TXT record at the provider of your DNS, which a certificate for a wildcard needs. *)
  type dns_provider = Paw.Acme.dns_provider = { upsert_txt : name:string -> value:string -> unit; remove_txt : name:string -> unit }

  (** Certificates for the hosts of the endpoints. The environment has the last word: [FENNEC_ACME_EMAIL],
      [FENNEC_ACME_STAGING], and [FENNEC_ACME] with 1 or 0 for ordering any at all.

      {b Where they are kept} has to outlive the server, because an authority gives the same certificate only a few times
      in a week: a folder, [$FENNEC_ACME_DIR] or else [~/.local/state/fennec/acme], which in a container has to be a
      volume. For several servers that share no folder make a {!Paw.Cert_store.t} of your own, over a database or a
      Kubernetes secret, say.

      @param email whom Let's Encrypt may write to; it does not need to know
      @param store where they are kept
      @param staging Let's Encrypt's authority for trying out, whose certificates nobody trusts
      @param domains instead of the hosts of the endpoints
      @param directory another authority that speaks ACME
      @param dns_provider proves each name through the DNS, and so also a wildcard such as ["*.example.com"]
      @param on_demand says whether a host that no endpoint names may have one, too: the domain of a customer, which gets
      its certificate when somebody comes for it for the first time *)
  val auto :
    ?email:string ->
    ?store:Paw.Cert_store.t ->
    ?staging:bool ->
    ?domains:string list ->
    ?directory:string ->
    ?dns_provider:dns_provider ->
    ?on_demand:(string -> bool) ->
    unit ->
    config
end

(** {1 Entry point} *)

(** Declare an endpoint where nobody is signed in — the public site beside an authenticated one:
    [Paw.endpoint ~name:"web" () |> … |> Fennec.anonymous]. Every request there is anonymous whatever
    cookie it carries (two endpoints on one cookie domain share the cookie), so its SSR renders and its
    live socket see exactly what a stranger sees, and its responses are never marked [private] — a
    shared cache may keep them. No accounts routes mount there. By the endpoint's name. *)
val anonymous : Paw.Endpoint.t -> Paw.Endpoint.t

(** [not_found ()] — the record isn't there, or isn't there for the caller (what you may not see reads
    as what doesn't exist). Raise it from a workflow, a route, a page: a page render answers with the
    app's not-found page, a route with a 404, a method with a ["404"] error. Raises {!Fur.Missing}. *)
val not_found : unit -> 'a

(** [forbidden reason] — the caller may not do this, and is told [reason]: a 403 (a ["403"] method
    error). Raises {!Fur.Forbidden}. *)
val forbidden : string -> 'a

(** [invalid ?field reason] — throw a validation error from a workflow: the input can't be taken as
    given, and the caller is told [reason] — [Fennec.invalid ~field:"name" "Give the den a name"]. A form's submit re-renders the form with it
    beside [field] (or above the form); a method answers a ["422"] error, a route a 422. Raise it from
    the workflow that checks the rule, so every caller refuses alike. Raises {!Fur.Invalid}. *)
val invalid : ?field:string -> string -> 'a

(** What an [access], a [load], a [submit], a [call] and the like say without [Fennec.] in front: [Accounts.me ()], [forbidden "…"]. It is short,
    because each module in here is a name that no file of an app can have. *)
module In_reach : sig
  module Accounts = Accounts
  module Mail = Mail
  module Pulse = Pulse
  module Fur = Fur

  val is_dev : bool
  val sleep : float -> unit
  val net : unit -> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
  val parallel : (unit -> 'a) list -> 'a list
  val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b
  val not_found : unit -> 'a
  val forbidden : string -> 'a
  val invalid : ?field:string -> string -> 'a
end

(** Start the server with the given endpoints, blocking. In dev mode, livereload is
    automatically wired (unless [FENNEC_DEV_LIVERELOAD=0]). In prod, one port is bound and
    endpoints are selected by Host header — serve multiple domains from one process by giving each
    endpoint its [~hosts] ({!Paw.endpoint}). It shuts down gracefully on SIGINT/SIGTERM: it stops accepting and drains the
    in-flight requests, then returns (a zero-downtime deploy). An invalid endpoint configuration (clashing
    domains, two catch-alls, a bad host pattern) fails loudly at boot with a clear message.

    [~on_error] receives every request-scoped error and returns a response. The default
    renders plain text (500 / 503 / 404). A route that raises {!not_found} is answered exactly as a
    route that isn't there ([No_route]) — one branded 404 covers both; {!forbidden} is a 403 with its
    reason. Override to render JSON, branded error pages, or
    log to a structured sink — one function, one place.

    [~on_start] runs once at boot — after the data layer is live, before any connection is served and
    before the [@cron] scheduler starts: the place to seed a dev database.
    Every publication, method, workflow and reaction is already registered (their libraries link whole), and the
    runtime's clock and network are ambient ({!sleep}, {!net}), so it takes nothing:
    {[ let setup () = if Fennec.is_dev then Demo.seed ()
       let () = Fennec.serve ~on_start:setup [ web ] ]}

    [~timeout] (30 seconds) is how long a client may stand still while it sends a request or takes an answer, and
    [~max_conns] (10,000) how many connections there may be at a time. {!Paw.Server.run} has all limits.

    [~tls] serves https with a certificate of your own ({!Tls}), and [~acme] with those that it orders from Let's Encrypt
    for the hosts of the endpoints ({!Acme}); that one wins when both are there. In production port 443 has the app then,
    and port 80 sends everybody on to it.

    Accounts is native: Fennec prepends the identity paw to every endpoint ({!anonymous} ones excepted) and live/DDP wiring
    exposes [user_id] plus built-in Accounts methods without manual paws or method registration.
    With no login, identity remains anonymous ([None]) and ["currentUser"] returns the anonymous
    session payload.

    The Accounts setup is the app's {!Accounts.declare}d config (in [workflows/]) — it parameterizes
    the native instance and auto-wires the routes + DDP methods it implies. {b Declaring nothing leaves
    Accounts at its defaults} — every optional feature off, all methods on, anonymous identity [None].

    This is the single place that starts the server — a second call is a runtime error.
    The CLI's discovery ([fennec discover]) finds this call site automatically. *)
val serve :
  ?timeout:float ->
  ?max_conns:int ->
  ?tls:Tls.t ->
  ?acme:Acme.config ->
  ?on_error:(request_error -> Paw.Http.response) ->
  ?on_start:(unit -> unit) ->
  Paw.Endpoint.t list ->
  unit

(** {1 Console (dev-only seam)}

    The interactive console ({!Fennec_console_engine}) links the OCaml toplevel, so it must never reach
    the production binary. It registers itself through {!set_console_hook} — set by the dev byte build's
    engine at load time, never present in a native release build — so {!serve}, in dev, can start the
    in-process REPL eval socket without {!Fennec}'s core ever referencing the compiler. This is the same
    dev-capability seam as {!Mail.set_dev_capture}; applications never call it. *)

(** A console starter the engine registers: given the live runtime ([sw]/[net]/[sleep]) and the app's
    declared [endpoints], it forks the eval-socket listener into [sw]. The engine self-gates on
    [FENNEC_CONSOLE_SOCK], so it opens nothing unless the fennec tooling provided a socket path. *)
type console_start =
  sw:Eio.Switch.t ->
  net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  sleep:(float -> unit) ->
  endpoints:Paw.Endpoint.t list ->
  unit

(** Register the console engine's starter (dev byte build only). {!serve} invokes it in dev. *)
val set_console_hook : console_start -> unit

(** Run a pure interactive console — boot the data-layer runtime (same backend, accounts, and ambient
    switch as {!serve}; the persistent burrow in dev, shared on disk with a running server), start the
    eval engine, and block. NO HTTP listener.

    This is the entire [main] of a dedicated console build: a byte executable that links
    {!Fennec_console_engine} and runs [let () = Fennec.console_run ()]. Because it never calls {!serve},
    the CLI's server discovery ignores it — adding a console build never disturbs the app's one real
    server. [fennec console] builds and runs such a target. Exits with a message if the engine isn't
    linked (a non-console build). It boots with the app's {!Accounts.declare}d setup, exactly as
    {!serve} does — an operator's phrase is authorized like a request. *)
val console_run : unit -> unit
