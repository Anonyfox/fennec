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
    styles, body). *)
val default_template : Fur.Doc.ctx -> Fur.vnode

(** [scope conn f] runs a handler's render [f] in its own per-request context (seed + Head isolation)
    with THIS request's URL as the ambient router state — so a handler's view reads [Fur.query] /
    [Fur.query_params], [Fur.param] (the route's path params) and the current path exactly as a page
    does during SSR. {!answering} does this; a
    hand-written handler that renders a view reading the URL does the same.
    @param of_app the pages that [Fur.p] knows *)
val scope : ?of_app:Fur.Router.t -> Conn.t -> (unit -> 'a) -> 'a

(** [respond conn html] answers with a page that has been rendered. If the browser asks for one value of it, the
    {!Fur.Data.local} of a component in it, it answers with that instead, or with a 404 when there is none; not with a
    [~status], for then the page says no, or what is wrong in a form. {!html} and {!serve} do this. *)
val respond : ?status:int -> Conn.t -> string -> Conn.t

(** The layouts of a page that answers its address by itself. They are HTML there, also in a live app: the script of the page, if it has one, is for the
    page alone. *)
type around

(** [around app ~within at]: the layout of this app, those [within] it as {!Fur.Router.page} has them, and the address of the page, ["/s/orders/:id"]. For what
    is not there only that of the app stands around its [not_found]. *)
val around : Fur.Mount.t -> within:(string * Fur.Router.page) list -> string -> around

(** Render a component tree to a full HTML response, STATIC (no JS/hydration). [~head] appends to the
    resolved Head metadata; [~styles] inlines scoped CSS; [~template] overrides the document shell.
    Inside {!scope}, a view that called [Fur.not_found ()] (its record isn't there) answers 404, like a
    routed page; an explicit [~status] wins. [~lead] is rendered AFTER the view and placed before it —
    a notice that depends on what the view did (see [Form.again_html]). [~around] stands around it all. *)
val html :
  ?status:int ->
  ?styles:string ->
  ?head:string ->
  ?template:(Fur.Doc.ctx -> Fur.vnode) ->
  ?around:around ->
  ?lead:(unit -> Fur.vnode) ->
  Conn.t ->
  Fur.vnode ->
  Conn.t

(** {2 What the ppx makes of a page}

    A page with a [load] or a [submit] answers its address by itself, in the frame of its app. *)

(** What a page is in: the styles, the document and the layouts of its app, and what is shown in there when something is not there. *)
type frame = {
  styles : string;
  template : Fur.Doc.ctx -> Fur.vnode;
  around : around option;
  missing : unit -> Fur.vnode;
}

val frame :
  ?styles:string -> ?template:(Fur.Doc.ctx -> Fur.vnode) -> ?around:around -> ?missing:(unit -> Fur.vnode) -> unit -> frame

(** {!html} in this frame. The view is called while the page is drawn, once: see {!Fennec_fur_handler.Drawing}. *)
val shown : ?status:int -> ?lead:(unit -> Fur.vnode) -> frame -> Conn.t -> (unit -> Fur.vnode) -> Conn.t

(** [answering frame conn answer] is [answer ()] for this request, with its address in reach as in {!scope}. What is not there is a 404
    with [frame.missing], whoever says so: what [access] asks, a [load], a [view] or the workflow behind a [submit]. *)
val answering : frame -> Conn.t -> (unit -> Conn.t) -> Conn.t

(** A page of its own in the place of the one that was asked for, [~status] says why. Only the layout of the app stands around it. *)
val instead : status:int -> frame -> Conn.t -> (unit -> Fur.vnode) -> Conn.t

(** {!instead} with [frame.missing] and a 404. *)
val not_there : frame -> Conn.t -> Conn.t

(** For whom the layouts of an app are drawn: those of a live one live in the browser as well. *)
val by : Fur.Mount.t -> Fennec_fur_handler.Drawing.by

(** The answer of a [load]: [live] for what it renders, [plain] for what it wants as HTML, and all the others as they are. *)
val answer :
  Conn.t -> live:('p -> Conn.t) -> plain:('p -> Conn.t) -> 'p Fennec_fur_handler.Handler.outcome -> Conn.t

(** [given load view] is [view], which knows from [load] what it shows. *)
val given : (Conn.t -> 'p Fennec_fur_handler.Handler.outcome) -> ('p -> 'a) -> 'p -> 'a

(** A page that goes on in the browser: the name of its file, where its script is, and the codec of what goes along. *)
type 'p live = { name : string; script : string; codec : 'p Sift.t }

(** Loads, renders and answers. Without a [live] the page is plain HTML. In a live page the view has a parameter of the route only if
    [load] puts it into the payload. *)
val serve :
  ?live:'p live -> frame -> load:(unit -> 'p Fennec_fur_handler.Handler.outcome) -> view:('p -> Fur.vnode) -> Conn.t -> Conn.t

(** Answer a vnode FRAGMENT (no document shell) — partials / progressive swaps. *)
val fragment : ?status:int -> Conn.t -> Fur.vnode -> Conn.t

(** Redirect, with a flash message for the next page if there is something to say (post-redirect-get): the
    notice [~flash:"Saved"] ([Fur.flash ()]) or the alert [~alert:"Not possible"] ([Fur.alert ()]). *)
val redirect : ?status:int -> ?flash:string -> ?alert:string -> Conn.t -> string -> Conn.t

(** Read + clear the notice a prior {!redirect} set. *)
val flash : Conn.t -> Conn.t * string option

(** Read + clear one slot — ["flash"] or ["alert"] — a prior {!redirect} set. *)
val take : Conn.t -> string -> Conn.t * string option

(** A method-override hidden field so an HTML form can drive PUT/PATCH/DELETE (pair with
    [Paw.Method_override]). *)
val method_field : string -> Fur.vnode

(** {!Fur.Missing}, re-exported: a load, a view or a submit that raises it is
    answered with {!missing_view} in the handler's own template, status 404. *)
exception Missing

(** The body a handler answers [Missing] with: "Not found", and a way back. *)
val missing_view : unit -> Fur.vnode
