(** Whom a certificate is for, as its subject: [CN=example.com].

    {[ X509.Signing_request.create (Common_name.subject "example.com") key ]} *)

(** A name of more than 64 letters cannot be a common name (RFC 5280), and the subject is empty then: what a client looks at
    are the alternative names, which have them all. *)
val subject : string -> X509.Distinguished_name.t
