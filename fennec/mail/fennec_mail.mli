(** Fennec's outbound email — the [Mail] facade. One env knob ([MAIL_URL]) picks the transport, exactly
    like the data layer's [MONGO_URL]; with it unset, mail is logged to stdout so development needs zero
    configuration. Compose a {!t}, then {!send} it through the ambient transport.

    {[ let m = Mail.make ~from:(Mail.Address.v ~name:"Acme" "no-reply@acme.com")
                 ~to_:[ Mail.Address.v "ada@example.com" ] ~subject:"Hello"
                 ~text:"Welcome!" ~html:"<h1>Welcome!</h1>" ()
       in
       match Mail.send m with Ok () -> () | Error e -> log (Mail.string_of_error e) ]} *)

(** Email addresses (see {!Mail_address}). *)
module Address = Mail_address

(** The low-level SMTP client (see {!Mail_smtp}) — exposed for building a custom-port SMTP transport. *)
module Smtp = Mail_smtp

(** A file attachment (see {!Mail_mime.attachment}). *)
type attachment = Mail_mime.attachment = { filename : string; content_type : string; content : string }

(** A message to send. Provide [from], at least one recipient ([to_]/[cc]/[bcc]), and at least one body
    ([text]/[html]). [bcc] recipients receive the mail but never appear in any header. *)
type t = {
  from : Address.t;
  to_ : Address.t list;
  cc : Address.t list;
  bcc : Address.t list;
  reply_to : Address.t option;
  subject : string;
  text : string option;
  html : string option;
  headers : (string * string) list;
  attachments : attachment list;
}

(** Build an email message — the optional fields default to empty/none. *)
val make :
  from:Address.t ->
  ?to_:Address.t list ->
  ?cc:Address.t list ->
  ?bcc:Address.t list ->
  ?reply_to:Address.t ->
  subject:string ->
  ?text:string ->
  ?html:string ->
  ?headers:(string * string) list ->
  ?attachments:attachment list ->
  unit ->
  t

(** The same of markup, as a file of [web/emails/] has it: the styles of the components are in their elements, there is a text beside the HTML, and a link to
    ["/orders/7"] has the host of the [endpoint] in front, the first one if it is not said. [lang] is the language, ["en"] if nobody says it. *)
val of_view :
  from:Address.t ->
  ?to_:Address.t list ->
  ?cc:Address.t list ->
  ?bcc:Address.t list ->
  ?reply_to:Address.t ->
  ?headers:(string * string) list ->
  ?attachments:attachment list ->
  ?lang:string ->
  ?endpoint:string ->
  subject:string ->
  Fur.vnode ->
  t

(** Why a send failed. *)
type error =
  | Invalid_message of string  (** the message itself is unsendable (no recipient, no body, an address that is none) *)
  | Transport_error of string  (** the transport failed (connection / TLS / SMTP rejection) *)

(** A human-readable description of a send error. *)
val string_of_error : error -> string

(** The serialized RFC-5322/MIME bytes — exposed for custom transports and tests. *)
val to_mime : t -> string

(** A transport delivers a message. The whole pluggability of the system is this one type. *)
type transport = t -> (unit, error) result

(** {1 Built-in transports} *)

(** Render the message to [out] (default: stdout) instead of sending — the dev default and the target of
    an unset [MAIL_URL]. Verification/reset links land in the log, clickable. *)
val log_transport : ?out:(string -> unit) -> unit -> transport

(** A test transport: it records every message and never sends. The returned thunk reads them back. *)
val capture : unit -> transport * (unit -> t list)

(** An SMTP transport over {!Smtp} (the EHLO domain defaults to the sender's domain per message). *)
val smtp_transport : net:_ Eio.Net.t -> Smtp.config -> transport

(** What [MAIL_URL] says: [smtp://user:pass@host:port] (STARTTLS), [smtps://…] (TLS from the start, as port 465 always has it), or, when
    it is not set, {!log_transport}. Letters that mean something in a URL stand there as [%40]. The password is only sent over TLS, unless the server
    is on this machine or in a private network with it.
    @raise Invalid_argument if it says something else, with a sentence that does not show it *)
val transport_of_env : net:_ Eio.Net.t -> unit -> transport

(** {1 The ambient transport} *)

(** Install the ambient transport from [MAIL_URL], unless the app has one of its own ({!set_transport}). {!Fennec.serve} calls this
    once, next to the data-layer boot. *)
val boot : net:_ Eio.Net.t -> unit -> unit

(** Override the ambient transport at runtime — Meteor's [Email.customTransport] (e.g. POST to a provider
    HTTP API via {!Paw.Client}). *)
val set_transport : transport -> unit

(** Register a hook run before each send; returning [false] silently drops the message — Meteor's
    [Email.hookSend] (filtering, allow-lists, a global send freeze in tests). *)
val on_before_send : (t -> bool) -> unit

(** Tee a copy of every DELIVERED message to [f] (in addition to — not instead of — the real transport):
    the seam the built-in dev mailbox ([/_fennec/mailbox], installed by {!Fennec.serve} in dev) uses. It
    fires at delivery — an inline {!send}, or the outbox worker's {!deliver} for a workflow mail — so a mail
    whose transaction rolled back is never seen. One observer; unset by default (production keeps it off,
    so nothing is retained). [f] is run inside a [try] and never breaks a send. *)
val set_dev_capture : (t -> unit) -> unit

(** Remove the {!set_dev_capture} observer. *)
val clear_dev_capture : unit -> unit

(** Install a deferred-send hook. A message the hook ACCEPTS (returns [true]) is taken by it — the effects
    outbox — and NOT sent inline; {!Fennec.serve} wires this so a send made inside a workflow or reaction
    is recorded in the transaction and delivered durably by the outbox worker, and so is one of {!send_later}
    ([~later:true]). Any other (the hook returns [false]) is sent inline. Default: no hook. *)
val set_deferred_send : (later:bool -> t -> bool) -> unit

(** Deliver now, through the ambient transport (and the {!set_dev_capture} tee) — skipping the
    {!on_before_send} hooks and the deferred-send gate. The effects outbox's worker calls this for a
    workflow's mail; an app calls {!send}. *)
val deliver : t -> (unit, error) result

(** Send an email through the ambient transport (or {!log_transport} if {!boot} has not run). Runs the
    {!on_before_send} hooks first. It comes back when the mail server has the message, or does not take it.
    Inside a workflow or reaction the message is delivered from the outbox once the transaction commits — one
    that fails is told in the log and tried again, with growing pauses, for three days. *)
val send : t -> (unit, error) result

(** {!send} for whoever does not wait for the mail server: the outbox has the message, as if it came from a workflow, and sends it within
    a second. A visitor who has asked for a mail gets an answer at once then, also while the mail server is slow or away. Only a message
    that can never be sent is an [Error]. (Without {!Fennec.serve}, as in a test, and in an app without a database there is no outbox and it is {!send}.) *)
val send_later : t -> (unit, error) result

(** {!send_later} for whoever can do nothing about it: a mail that can never be sent, to an address that is none, is told in the log. This is the
    [send_to] of the files in [web/emails/]. *)
val post : t -> unit
