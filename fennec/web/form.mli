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

(** {1 One Form, both surfaces — the client primitive + codec-driven attrs, re-exported}

    The CLIENT form primitive (the top-level [Form] module of [fennec.fur.form]) re-exported here, so a
    server-rendered handler and a browser SPA component reach the SAME [Form.signal] / [Form.input_attrs]
    under one name, validating the SAME ['a Sift.t] with the SAME {!Sift.error} shape. The full reactive
    surface ([value]/[valid]/[field_error]/[submit]…) lives on [fennec.fur.form] for client components;
    here we surface the constructor and the codec-driven HTML5 attrs a server-rendered [<input>] uses. *)

(** A reactive client form over a codec — see [fennec.fur.form]'s [Form.t]. ([Fur_form] is that module
    under a collision-free name, since this unit is itself named [Form].) *)
type 'a live = 'a Fur_form.t

(** [signal codec init] — a fresh reactive client form (see [fennec.fur.form]'s [Form.signal]). *)
val signal : 'a Sift.t -> 'a -> 'a live

(** [input_attrs field] — the HTML5 constraint attrs ([required]/[maxlength]/[type=email]/…) for one
    typed field handle, straight off the codec. Drop onto a server-rendered [<input>] so the browser
    enforces the model's refinements natively, with no hand-duplication. *)
val input_attrs : _ Sift.field -> Fur.attr list

(** [field_attrs view required] — the pure core {!input_attrs} builds on. *)
val field_attrs : Sift.view -> bool -> Fur.attr list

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

(** The error messages attached to one field (by wire name) — inline feedback when re-rendering.
    Pass a field handle from the model's generated [Fields] module. *)
val field_errors : _ Sift.field -> Sift.error list -> string list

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

(** The per-render context a form handler's [view] receives: the conn (for {!csrf} + {!value}), the
    flash from a prior {!redirect}, and the validation errors from a failed {!read}. The ppx builds it;
    [view] only reads it (a plain value — concurrency-safe). *)
type ctx

(** Build the view-state from the connection, the flash message, the alert and the validation errors. *)
val ctx : conn:Conn.t -> flash:string option -> ?alert:string -> errors:Sift.error list -> unit -> ctx

(** The flash banner: the notice ([p.flash]) and the alert ([p.flash.alert], [role="alert"]); empty
    without a message. *)
val flash : ctx -> Fur.vnode

(** This form's CSRF hidden field (= {!Handler.csrf_field}; empty without the Csrf paw). *)
val csrf : ctx -> Fur.vnode

(** An edit form's stored record, typed: [let f = Form.prefill f codec { title = l.title; region = l.region; … }]
    — the record literal is the form's own type (the compiler checks every field is given), and the
    codec writes each one as its input would submit it (an enum as its slug, a number as digits, a
    ticked box, a list as repeated values). {!value}/{!checked}/{!values} then start from it before
    the first POST — no per-field [~initial], no [string_of_int]. *)
val prefill : ctx -> 'a Sift.t -> 'a -> ctx

(** A typed value as the [(name, value)] pairs a form would submit for it (the inverse of {!parse_assoc};
    {!prefill} is built on it). *)
val wire_pairs : 'a Sift.t -> 'a -> (string * string) list

(** What an input shows: on the re-render after a POST, exactly what was submitted for [name] (a field
    the user cleared stays cleared); before any POST, [initial] if given, else the {!prefill}ed value,
    else [""]. *)
val value : ?initial:string -> ctx -> string -> string

(** A checkbox's state, the same way: after a POST whether it was ticked (an unticked box sends
    nothing), before it [initial] if given, else whether the {!prefill}ed record has it ticked. *)
val checked : ?initial:bool -> ctx -> string -> bool

(** Every value of a multi-valued field (a checkbox group, a multi-select), the same way: after a POST
    the submitted ones, before it the {!prefill}ed list. *)
val values : ctx -> string -> string list

(** Whether this render answers the form's own POST — a re-render after a refused submit. *)
val posted : ctx -> bool

(** The inline validation error(s) for one field, by wire name (empty when it validated). *)
val error : ctx -> string -> Fur.vnode

(** The errors the current render placed no {!error} slot for — a field the page doesn't show, or the
    form as a whole. Meaningful after the view rendered. *)
val unshown : ctx -> Sift.error list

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
