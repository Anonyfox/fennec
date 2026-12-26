(** Typed form INPUT over the SAME {!Sift} model that powers collections and DDP methods — the input
    half of a handler. {!read} coerces the stringly request a form (or query) submits into the shape's
    BSON and runs the codec's full decode + validation, so the handler gets a typed value with the
    model's refinements enforced and per-field errors for re-rendering. No HTML building — forms are
    authored as plain [.mlx] markup; this module only reads the request.

    {[ let post conn =
         match Form.read Message.codec conn with
         | Ok m -> ignore (Messages.create m); Handler.redirect conn "/thanks" ~flash:"Sent!"
         | Error errs -> Handler.html ~status:422 conn (Contact_page.view ~errors:errs ()) ]} *)

(** The connection type the form helpers take (Paw's, re-exported). *)
module Conn = Paw.Conn

(** What a page shows of a form, and the live form of the browser: a component with some of the fields has the same [Form] on both sides. *)
include module type of struct include Fennec_fur_form.Form end

(** {1 What was sent} *)

(** Where {!read} takes the pairs from: the request [Body] (a POSTed form — the default) or the
    [Query] string (a GET filter/search form). *)
type source = Body | Query

(** [read ?from ?inject ?ignore codec conn] coerces + validates the submitted pairs into [codec]'s
    type. Repeated keys feed a list field; dotted keys ([author.name]) feed an embedded record; an
    absent checkbox reads [false]; an absent non-bool field defers to the codec's
    required/optional/default rule; a coercion failure is a per-field error (its redundant "missing"
    decode error suppressed). A line break is one character, as [maxlength] counts it. [~inject] supplies server-controlled fields that OVERRIDE any
    client-submitted value (mass-assignment safety); [~ignore] drops named keys from user input.
    A form with no fields of its own — a file upload (read with [Paw.Conn.file]), a confirm button —
    takes [Sift.unit] as its codec. *)
val read :
  ?from:source ->
  ?inject:(string * string) list ->
  ?ignore:string list ->
  'a Sift.t ->
  Conn.t ->
  ('a, Sift.error list) result

(** {!read} over an explicit assoc list — the testable core (no {!Conn}). *)
val parse_assoc : 'a Sift.t -> (string * string) list -> ('a, Sift.error list) result

(** What the user just submitted for [name], [""] if nothing — repopulate an input when re-rendering. A line break is one ["\n"], as
    in the textarea; the raw value is {!Paw.Conn.body_param}. *)
val submitted : Conn.t -> string -> string

(** The canonical validation-error summary (zod's [flatten] / Ecto's [traverse_errors] shape):
    top-level (path-less) messages separated from per-field messages keyed by wire name. *)
type error_summary = { form_errors : string list; field_errors : (string * string list) list }

(** Group validation errors into the {!error_summary} shape. *)
val summary : Sift.error list -> error_summary

(** {2 Form-handler view-state + outcome}

    A [web/handlers/<name>.mlx] FORM handler is [view : ctx -> vnode] + [submit : conn -> t -> outcome]
    (the fur ppx generates GET/POST/serve). The [view] reads this {!ctx}; [submit] returns an {!outcome}. *)

(** The form of this request: with what was sent if it is a POST. *)
val of_conn : ?flash:string -> ?alert:string -> ?errors:Sift.error list -> Conn.t -> ctx

(** The 422 re-render a form handler answers on [Again] / invalid input: the view over the errors, with
    every error it had no slot for listed in a [role="alert"] list ([ul.errors.form-errors]) before it —
    so a refusal is never silent. Generated for every [.mlx] form handler. *)
val again_html :
  ?styles:string ->
  ?template:(Fur.Doc.ctx -> Fur.vnode) ->
  Conn.t ->
  Sift.error list ->
  (ctx -> Fur.vnode) ->
  Conn.t

(** What a form handler's [submit] returns — the framework renders it, so re-rendering HTML (error
    states, awaiting corrections) is first-class: re-show the form with errors ([Again] — input
    preserved; codec-invalid input auto-does this), [Redirect] (post-redirect-get), or an arbitrary
    [Page]. Build with {!again}/{!redirect}/{!page}. *)
type outcome =
  | Again of Sift.error list
  | Redirect of { url : string; flash : string option; alert : string option }
  | Page of Fur.vnode

(** Re-render the form with these per-field errors (wire-name, message), 422. *)
val again : (string * string) list -> outcome

(** What the ppx makes of a file of [web/handlers/] with a [submit]: a GET shows [view]; a POST reads the form through [codec] and
    gives it to [submit]. Input that is not valid shows the form again with all that was typed, and so does a refusal of [submit]:
    [Fur.Invalid] has its reason beside the field, [Sift.Invalid] of a collection each of its own, and [Fur.Forbidden] stands above
    the form. A record that is not there is a 404 with [missing] as its page. *)
val serve :
  ?styles:string ->
  ?template:(Fur.Doc.ctx -> Fur.vnode) ->
  ?missing:(unit -> Fur.vnode) ->
  codec:'a Sift.t ->
  view:(ctx -> Fur.vnode) ->
  submit:(Conn.t -> 'a -> outcome) ->
  Conn.t ->
  Conn.t

(** Post-redirect-get, optionally carrying the notice [~flash:"Saved"] or the alert [~alert:"Not
    possible"] to the next page ([Fur.flash ()] / [Fur.alert ()]). *)
val redirect : ?flash:string -> ?alert:string -> string -> outcome

(** Render an arbitrary result page (200). *)
val page : Fur.vnode -> outcome

(** {1 More than one action in a file}

    [let%action remove ~user () = …] in a page of [web/handlers/] is what one of its buttons does. In the [view] it is its link, for the form of
    that button. An argument with a label stands in the link; the first one without is [()]; each further one is a field of the form by its name,
    [(role : Mate.role)], or the whole form, [(t : Invite.t)]. [~conn] is the connection. The ppx makes these calls of it. *)

(** Back to the page that the button stands on, with its query. *)
val stay : ?flash:string -> ?alert:string -> unit -> outcome

(** A POST to a link of {!Fennec_fur_handler.Action} runs that action of [actions], and everything else is the page's, [serve]. A refusal, of the
    form's fields or by a workflow, is the alert on the page; what is not there is a 404. *)
val acting :
  ?styles:string ->
  ?template:(Fur.Doc.ctx -> Fur.vnode) ->
  ?missing:(unit -> Fur.vnode) ->
  actions:(string * (Conn.t -> outcome)) list ->
  (Conn.t -> Conn.t) ->
  Conn.t ->
  Conn.t

(** An argument out of the link. One that is no such value is a 404: nobody has written that link. *)
val part : 'a Sift.t -> Conn.t -> string -> 'a

(** One field of the form that was sent. @raise Sift.Invalid with what is wrong *)
val field : 'a Sift.t -> Conn.t -> string -> 'a

(** All of it, by its model. @raise Sift.Invalid with what is wrong *)
val whole : 'a Sift.t -> Conn.t -> 'a
