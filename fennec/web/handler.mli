(** The handler response side — render a {!Fur} component tree to an HTML response through the SAME SSR
    engine the SPA apps use (Head metadata + scoped [%%style] + a document template), but STATIC: no
    fast-render seed, no client bundle, no hydration — just server-rendered HTML, instantly. Plus the
    response niceties (redirect + flash, fragment) and the hidden-field helpers a hand-authored [.mlx]
    form needs. A handler is a [Conn.t -> Conn.t] that reads typed inputs ({!Form}/{!Action}), runs
    its Pulse/Accounts logic, and answers with one of these.

    {[ let get conn = Handler.html conn <main className="page"><Hero/> <Contact_form/></main>
       let post conn = match Form.read Message.codec conn with
         | Ok m -> ignore (Messages.create m); Handler.redirect conn "/thanks" ~flash:"Sent!"
         | Error errs -> Handler.html ~status:422 conn (Contact_form.view ~errors:errs ()) ]} *)

(** The connection type handlers take (Paw's, re-exported). *)
module Conn = Paw.Conn

(** A minimal static document shell (head with charset + responsive viewport + resolved metadata, scoped
    styles, body; no seed, no bundle). *)
val default_template : Fur.Doc.ctx -> Fur.vnode

(** [scope conn f] runs a handler's render [f] in its own per-request context (seed + Head isolation)
    with THIS request's URL as the ambient router state — so a handler's view reads [Fur.query] /
    [Fur.query_params], [Fur.param] (the route's path params) and the current path exactly as a page
    does during SSR. The generated [serve] of every [.mlx] form handler wraps itself in it; a
    hand-written handler that renders a view reading the URL does the same. *)
val scope : Conn.t -> (unit -> 'a) -> 'a

(** [respond conn html] answers with a page that has been rendered. If the browser asks for one value of it, the
    {!Fur.Data.local} of a component in it, it answers with that instead, or with a 404 when there is none; not with a
    [~status], for then the page says no, or what is wrong in a form. {!html} and the [serve] of a handler do this. *)
val respond : ?status:int -> Conn.t -> string -> Conn.t

(** Render a component tree to a full HTML response, STATIC (no JS/hydration). [~head] appends to the
    resolved Head metadata; [~styles] inlines scoped CSS; [~template] overrides the document shell.
    Inside {!scope}, a view that called [Fur.not_found ()] (its record isn't there) answers 404, like a
    routed page; an explicit [~status] wins. [~lead] is rendered AFTER the view and placed before it —
    a notice that depends on what the view did (see [Form.again_html]). *)
val html :
  ?status:int ->
  ?styles:string ->
  ?head:string ->
  ?template:(Fur.Doc.ctx -> Fur.vnode) ->
  ?lead:(unit -> Fur.vnode) ->
  Conn.t ->
  Fur.vnode ->
  Conn.t

(** Answer a vnode FRAGMENT (no document shell) — partials / progressive swaps. *)
val fragment : ?status:int -> Conn.t -> Fur.vnode -> Conn.t

(** Redirect, with a flash message for the next page if there is something to say (post-redirect-get): the
    notice [~flash:"Saved"] ([Fur.flash ()]) or the alert [~alert:"Not possible"] ([Fur.alert ()]). *)
val redirect : ?status:int -> ?flash:string -> ?alert:string -> Conn.t -> string -> Conn.t

(** Read + clear the notice a prior {!redirect} set. *)
val flash : Conn.t -> Conn.t * string option

(** Read + clear one slot — ["flash"] or ["alert"] — a prior {!redirect} set. *)
val take : Conn.t -> string -> Conn.t * string option

(** A CSRF hidden field for a hand-authored form (token from the conn; pair with [Paw.Csrf.make]).
    Empty when CSRF isn't active, so it's harmless to always include. *)
val csrf_field : Conn.t -> Fur.vnode

(** A method-override hidden field so an HTML form can drive PUT/PATCH/DELETE (pair with
    [Paw.Method_override]). *)
val method_field : string -> Fur.vnode

(** {!Fur.Missing}, re-exported for the generated handler glue: a view or a submit that raises it is
    answered with {!missing_view} in the handler's own template, status 404. *)
exception Missing

(** The body a handler answers [Missing] with: "Not found", and a way back. *)
val missing_view : unit -> Fur.vnode
