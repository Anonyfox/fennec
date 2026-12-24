(** The client for SMTP: it gives one mail to the server that sends it on, over a connection of its own ({!Paw.Dial}).

    It does what that needs: [EHLO], TLS from the start or with [STARTTLS], [AUTH PLAIN] or [AUTH LOGIN], and any number of
    recipients. The bytes of the mail come from {!Mail_mime}. *)

(** How the connection is secured. *)
type security =
  | Plaintext  (** not at all, whatever is sent: a mail catcher in development, the server of a test *)
  | Starttls
      (** [smtp://]: with TLS as soon as the server offers it, unless it is on this machine. The password is never sent in plain text to
          a server that is neither here nor in a private network: whoever is in between can take the offer away. *)
  | Implicit_tls  (** [smtps://]: with TLS from the start (port 465) *)

(** Where and how to submit: host, port, security and optional credentials. *)
type config = {
  host : string;
  port : int;
  security : security;
  user : string option;  (** with [pass]: who to sign in as *)
  pass : string option;
  ehlo_domain : string;  (** the name announced in EHLO (typically the sender's domain) *)
}

(** [send ~net config ~envelope_from ~recipients ~data] gives one mail ([data], from {!Mail_mime.serialize}) to the server, for every
    address in [recipients], with [envelope_from] as the one that bounces go to. If the server does not take it, or for none of the
    recipients, the [Error] is a sentence with its answer. One that it refuses among others is told in the log, for the others get the
    mail. It has two minutes for each answer. [authenticator] is the one of {!Paw.Dial.secure}. *)
val send :
  net:_ Eio.Net.t ->
  ?authenticator:X509.Authenticator.t ->
  config ->
  envelope_from:string ->
  recipients:string list ->
  data:string ->
  (unit, string) result
