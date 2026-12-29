(** Fennec — the userland facade.

    {[ (* server.ml *)
       let () =
         Fennec.serve
           [ Fennec.endpoint "shop" [ Routes.shop ];                                        (* all that is in web/apps/shop/ *)
             Fennec.endpoint "office" ~hosts:[ "office.example.com" ] [ Routes.office ] ] ]}

    {!serve} starts the server, {!endpoint} shows apps at a host. In here are also what an app is made of: {!Accounts}, {!Mail}, {!Pulse} for its data,
    {!Fur} for what is seen, and {!parallel} and {!both} for doing several things at a time.

    The HTTP toolkit below is {!Paw}, and it is there for whoever depends on [fennec]: a paw of one's own is a function of [Paw.Conn.t]. *)

(** Accounts: the framework-native identity/session substrate. Password/email/OAuth/OIDC/SAML/
    passkey/MFA/org/SCIM batteries, passwordless route helpers, passkey JSON ceremonies, OIDC
    ID-token verification, Mongo-shaped persistence, and Meteor-shaped auth words live here.
    Fennec installs Accounts everywhere: HTTP/SSR requests get {!Accounts.user_id}, live/DDP
    sessions inherit that user id, and the built-in Accounts methods are registered automatically.
    With no login cookie, identity is simply [None]. *)
module Accounts = Fennec_accounts.Accounts

(** Mails, over what one setting says: [MAIL_URL] picks the transport ([smtp://] STARTTLS, [smtps://] implicit TLS,
    or — unset — logged to stdout in dev). Compose a {!Mail.t} with {!Mail.make} and {!Mail.send} it;
    {!Fennec.serve} boots the ambient transport. A send inside a workflow or reaction is delivered from
    the outbox once it commits, exactly once. In dev every delivered message also lands in the dev
    mailbox at [/_fennec/mailbox], zero wiring. *)
module Mail = Fennec_mail

(** What the app says, in the language of whoever reads it: [t "Add to cart"], and [texts/de.po] has it in German. [during "de"] is for a test. *)
module Texts = Texts

(** The server's data layer — the scheduler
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
module Of_files = Of_files

module Who = Who

(** {1 Data that is already out there} *)

(** What the files of [migrations/] do: [let%migration "2026-12-26" = Fennec.Migration.each "products" in_cents]. *)
module Migration : sig
  type change = Fennec_pulse_workflow.Migration.change

  val set : (string * Fennec_bson.Bson.t) list -> change
  (** These fields of the row have these values: [set [ ("price", Bson.int 900) ]]. One below another is ["address.city"]. *)

  val unset : string list -> change
  (** It does not have these fields any more. *)

  val delete : change
  (** The row goes. *)

  val each : string -> ?where:Fennec_bson.Bson.t -> (Fennec_bson.Bson.t -> change list) -> unit
  (** [each "products" change] goes through the stored documents of a collection, as they are and not as the type is now, and asks for each what
      changes: [[]] is nothing. With [where] only through those that match. *)
end

(**/**)

module Web_root = Web_root

(**/**)

module Private = Private
module Translations = Fennec_translations

(** [endpoint "shop" [ Routes.shop ]] shows the app of [web/apps/shop/]: all its pages, forms, addresses for machines, and its files. To add a second app,
    make its folder there with a [layout.mlx], and add its name to this list. [Routes] is made of the files, and an app that is in no list stops the
    start.

    What a request passes is the same everywhere, in this order: a health check ([/healthz]), the log, security headers, one form for each address
    ([//a/] is [/a]), the files, the session, [around], the live socket if something is live, and then who may open the page, and the page. There is
    CSRF protection for each form and each button: they are taken only from our own pages. An address for machines is not taken from a page of somebody else that comes with our cookies,
    and a webhook needs no exception.

    @param hosts whom it is for: ["example.com"], ["*.example.com"], or all others, ["*"], which it is without this. Under [fennec dev] each endpoint has a
      port of its own
    @param around paws of your own, for every request that is not for a file: the tenant of a host, a header
    @param also further addresses of a page with a [load] or a [submit]: [~also:[ ("/hi/:name", "/greet") ]]. It is guarded and framed there as at its own,
      and [Fur.param "name"] says what stands in the address
    @param moved addresses that a page once had, each with that of today: [~moved:[ ("/products/:id", "/p/:id"); ("/blog/*", "/articles/*") ]]. Links and search
      engines are sent on for good
    @param pwa it can be installed, and opens without a connection, see {!Pwa}

    What goes wrong is shown by the app: [error.mlx] beside its layout says it, in that layout, with [let view ~status ~why = …], and [not_found.mlx] what is not there. A
    program gets it as JSON.

    It is an endpoint of {!Paw}, so more can stand behind it:
    [Fennec.endpoint "admin" [ Routes.admin ] |> Paw.use_matched (Paw.Basic_auth.make ~username ~password ())]. *)
val endpoint :
  ?hosts:string list -> ?around:Paw.t list -> ?also:(string * string) list -> ?moved:(string * string) list -> ?pwa:Pwa.t -> string -> Web_app.t list -> Paw.Endpoint.t

(** {1 Helpers} *)

(** Whether this process is for whoever works on the app: [fennec dev], a test, a program that still lies in dune's [_build]. A
    release is production, wherever it lies. [FENNEC_ENV] with [development] or [production] overrides that. *)
val is_dev : bool

(** Whether this is a test: an inline one, a program of [test/core/], or the app while [fennec test] looks at it. What costs money or reaches
    somebody else has a stand-in then: [if Fennec.is_test () then sample else ask_the_model ()]. *)
val is_test : unit -> bool

(** {1 Settings of an installation}

    What one server has and another has not: a key, an address, a limit. It is declared at the top of the file that uses it, and is a function
    from there on:
    {[
      let key = Fennec.secret "STRIPE_KEY"
      let charge order = Stripe.post ~token:(key ()) order
    ]}
    It comes from the environment, on a developer's machine also from the file [.env] beside [server.ml], which git does not get. A server in
    production does not start while one is missing or cannot be read, and names all of them; in development only what needs it fails.
    [./shop settings] lists them, without their values. *)

val setting : ?default:string -> ?dev:string -> string -> unit -> string
(** Read an environment variable, a configuration value: [let country = Fennec.setting ~default:"DE" "SHOP_COUNTRY"]. Without a [default]
    production needs it. [dev] is what it is in development and in tests unless something is said. *)

val setting_as : (string -> 'a option) -> ?default:string -> ?dev:string -> string -> unit -> 'a
(** One that is no text: [let seats = Fennec.setting_as int_of_string_opt ~default:"5" "FREE_SEATS"]. *)

val setting_opt : string -> unit -> string option
(** One that the app can do without: [let search = Fennec.setting_opt "SEARCH_URL"]. *)

val secret : ?dev:string -> string -> unit -> string
(** Read a secret from the environment: put an API key here, or the password of another service. [let key = Fennec.secret "STRIPE_KEY"]. It has
    no default, and with [~dev:"for me only"] production refuses that one. [Paw.Token.same] compares it with what somebody sends. *)

(** Pause the current fiber for [s] seconds on the server's clock — only that fiber waits, never the
    domain (a method rate-limiting a caller, a retry backoff). Works anywhere under {!serve}.
    @raise Failure before the runtime is up. *)
val sleep : float -> unit

(** The server's network capability, for outbound connections (a webhook delivery, an HTTP client)
    from a method, a workflow or an outbox handler — no capture-at-boot needed.
    @raise Failure before the runtime is up. *)
val net : unit -> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t

(** The server's clock, for a library that wants one beside the network: a client that waits no longer than it was told to.
    To wait yourself there is {!sleep}.
    @raise Failure before the runtime is up. *)
val clock : unit -> float Eio.Time.clock_ty Eio.Resource.t

(** Run thunks concurrently (Eio fibers), returning results in order. *)
val parallel : (unit -> 'a) list -> 'a list

(** Run two thunks (of different types) concurrently. *)
val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b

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
      Fennec.serve ~acme:(Fennec.Acme.auto ()) [ Fennec.endpoint "web" ~hosts:[ "example.com"; "www.example.com" ] [ Routes.web ] ]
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
    [Fennec.endpoint "web" [ Routes.press ] |> Fennec.anonymous]. Every request there is anonymous whatever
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

(** [refuse ~status why] — no for any other reason, with its status and its headers: [refuse ~status:409 "This name is taken"], [refuse ~status:410 "Deleted"].
    It is answered as the other three are. *)
val refuse : ?headers:(string * string) list -> status:int -> string -> 'a

(** What an [access], a [load], a [submit], a [call] and the like say without [Fennec.] in front: [Accounts.me ()], [forbidden "…"]. It is short,
    because each module in here is a name that no file of an app can have. *)
module In_reach : sig
  module Accounts = Accounts
  module Mail = Mail
  module Pulse = Pulse
  module Fur = Fur

  val is_dev : bool
  val is_test : unit -> bool
  val sleep : float -> unit
  val net : unit -> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
  val clock : unit -> float Eio.Time.clock_ty Eio.Resource.t
  val parallel : (unit -> 'a) list -> 'a list
  val both : (unit -> 'a) -> (unit -> 'b) -> 'a * 'b
  val not_found : unit -> 'a
  val forbidden : string -> 'a
  val invalid : ?field:string -> string -> 'a
  val refuse : ?headers:(string * string) list -> status:int -> string -> 'a
end

(** Start the server with the given endpoints, blocking. In dev mode, livereload is
    automatically wired (unless [FENNEC_DEV_LIVERELOAD=0]). In prod, one port is bound and
    endpoints are selected by Host header — serve multiple domains from one process by giving each
    endpoint its [~hosts] ({!endpoint}). It shuts down gracefully on SIGINT/SIGTERM: it stops accepting and drains the
    in-flight requests, then returns (a zero-downtime deploy). An invalid endpoint configuration (clashing
    domains, two catch-alls, a bad host pattern) fails loudly at boot with a clear message.

    What goes wrong is told by the app whose address it is: [error.mlx] beside its layout, or [not_found.mlx], and to a program as
    [{"error": "Not Found", "status": 404}].

    Before the first connection the data is made what this program needs, one server after the other: [migrations/] run that have not run in this
    database, then what [let%ensure] says, and an empty database of development gets what [seed/] has.

    The finished program takes a few words: [./shop migrate] only does that and ends, [./shop run fix_prices --dry] tries a repair,
    [./shop accounts create ada --role admin] makes an account, [./shop settings] lists what it reads from its environment, and [./shop --help] says all of them.

    [~guard] is asked before every page, form, button, address, method and publication, over HTTP and over the socket. It gets the path or the name,
    and whether something changes there. {!Accounts.me} says who it is. This server only shows:
    {[ let look_only ~changes what = if changes && what <> "/login" then Fennec.forbidden "This is a demonstration, and keeps nothing"

       let () = Fennec.serve ~guard:look_only [ Fennec.endpoint "shop" [ Routes.shop ] ] ]}

    [~timeout] (30 seconds) is how long a client may stand still while it sends a request or takes an answer, and
    [~max_conns] (10,000) how many connections there may be at a time. {!Paw.Server.run} has all limits.

    [~grace] (8 seconds) is how long the end may take, once SIGTERM has come. Nobody new is let in then and no job begins; what has been asked is
    answered, open pages are sent to the next server, and a [[@cron]] or [[@every]] job that runs may finish. One that is broken off has changed nothing, and
    the next server runs it. Docker waits 10 seconds before it kills, Kubernetes 30: with long jobs raise both.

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
  ?grace:float ->
  ?max_conns:int ->
  ?tls:Tls.t ->
  ?acme:Acme.config ->
  ?guard:(changes:bool -> string -> unit) ->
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
