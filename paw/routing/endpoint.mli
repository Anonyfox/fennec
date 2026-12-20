(** An endpoint: an app's identity (name + host patterns) and its two-phase paw pipeline.
    Ports are not part of the endpoint — the runtime routes by Host in prod and assigns localhost
    ports in dev.

    {b Always-phase} paws ({!pipe}, {!use}, {!get}, {!post}, {!app}, …) run on every request.
    {b Matched-phase} paws ({!pipe_matched}, {!use_matched}) run ONLY after an always-phase paw
    answered (a route matched) — this prevents the "404 becomes 401" class of bugs.

    For protected pages or APIs, define routes/mounts first and put auth, rate limiting, or
    business middleware in the matched phase. Use the always phase for infrastructure that really
    must see every request, such as logging, request ids, static files, and method override.

    For simple apps (no matched-phase paws) behaviour is identical to a flat pipeline.

    {[
      Endpoint.make ~name:"admin" ~hosts:[ "admin.example.com" ] ()
      |> Endpoint.pipe [ Logger.make (); Security_headers.make () ]
      |> Endpoint.get "/api/health" (fun c -> Conn.json c {|{"ok":true}|})
      |> Endpoint.app ssr_handler
      |> Endpoint.pipe_matched [ Basic_auth.make ~username ~password () ]
    ]} *)

(** A named, host-scoped application with a two-phase paw pipeline. *)
type t

(** [make ~name ?hosts ()] — a named endpoint answering the given host PATTERNS (validated later by
    {!Host_router}). [hosts] defaults to [["*"]], the catch-all/default app. [name] is mandatory:
    a stable handle for the dev banner, tests, and tooling. *)
val make : name:string -> ?hosts:string list -> unit -> t

(** {1 Always-phase — runs on every request, matched or not} *)

(** Append a reusable always-phase pipeline (a paw list). It runs even when no route matches. *)
val pipe : Pipeline.t list -> t -> t

(** Append a single always-phase paw. It runs even when no route matches. *)
val use : Pipeline.t -> t -> t

(** Prepend a paw so it runs before the rest (e.g. the dev livereload injector). *)
val prepend : Pipeline.t -> t -> t

(** Route shorthand: add a GET handler for [pattern] to the always-phase pipeline. [?doc] says what
    the route is for — {!routes} lists it, {!describe} serves it. *)
val get : ?doc:string -> string -> Pipeline.t -> t -> t

(** Route shorthand: add a POST handler for [pattern] to the always-phase pipeline. *)
val post : ?doc:string -> string -> Pipeline.t -> t -> t

(** Route shorthand: add a PUT handler for [pattern] to the always-phase pipeline. *)
val put : ?doc:string -> string -> Pipeline.t -> t -> t

(** Route shorthand: add a DELETE handler for [pattern] to the always-phase pipeline. *)
val delete : ?doc:string -> string -> Pipeline.t -> t -> t

(** Route shorthand: add a PATCH handler for [pattern] to the always-phase pipeline. *)
val patch : ?doc:string -> string -> Pipeline.t -> t -> t

(** A declared route: its method, its pattern, and its [?doc] ([""] when it has none). *)
type route_info = { meth : Http.meth; path : string; doc : string }

(** Every route the endpoint declares, in declaration order. *)
val routes : t -> route_info list

(** [describe "/v1" (fun routes c -> …)] — a GET route that answers with the endpoint's own route
    list: an API that documents itself from the very table it serves, so the two never drift.
    [routes] is the final list (this route included, with [?doc]), computed once when the endpoint
    compiles. *)
val describe : ?doc:string -> string -> (route_info list -> Pipeline.t) -> t -> t

(** Mount a server-rendered FORM handler's [serve] at [pattern] for BOTH GET and POST in one call
    ([serve] dispatches on the method internally). Pair with Session + Csrf paws. The handler runs with
    its conn as {!Conn.current}, so its [view] can read the session / user like a page does. *)
val form : string -> Pipeline.t -> t -> t

(** Mount an SSR app: [render target] — the request path, plus [?query] (still encoded) when the request
    has one — returns [Some (html, status)] — the page and the HTTP status it
    carries (200 for a matched page, 404 when the app's router fell to its not_found page) — or [None] to
    decline so the request falls through (to a deeper paw, or the endpoint's own 404). The status channel
    is what turns an unmatched SSR route into a real 404 rather than a soft-404 (200). *)
val app : ?at:string -> (string -> (string * int) option) -> t -> t

(** {1 Matched-phase — runs only after a route in the always-phase answered} *)

(** Append a paw that runs only after a route matched. Auth, rate limiting, and business
    middleware belong here when protecting route handlers, SSR apps, or APIs — they should never
    fire on an unmatched request. *)
val use_matched : Pipeline.t -> t -> t

(** Append a pipeline that runs only after a route matched. Prefer this for a small stack such as
    session loading, login checks, authorization, and response decoration around matched routes. *)
val pipe_matched : Pipeline.t list -> t -> t

(** {1 Introspection} *)

(** The composed handler paw (always-phase → [if answered] matched-phase). Compile-once: contiguous
    runs of routes are compiled into an O(1) {!Route_table}, so call this at serve and reuse the
    result per request (never recompile per request). *)
val handler : t -> Pipeline.t

(** Duplicate (method, exact path) route declarations anywhere in the endpoint, as human-readable
    messages ([] when clean) — for fail-at-boot validation by {!Fennec.serve} / {!Paw.serve}. *)
val conflicts : t -> string list

(** The methods this endpoint declares for [path] (a static exact route, or a [:param]/[*splat]
    pattern that matches), with {!Route_table} matching semantics. The server unions this across every
    endpoint on the host once they all decline, to answer [405 Method Not Allowed] (with an [Allow]
    header) and automatic [OPTIONS] rather than a blanket [404]. [[]] when [path] matches no route. *)
val allowed_methods : t -> path:string -> Http.meth list

(** The endpoint's stable name (as given to {!make}). *)
val name : t -> string

(** The host patterns this endpoint answers (as given to {!make}). *)
val hosts : t -> string list
