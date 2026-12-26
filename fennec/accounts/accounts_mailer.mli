(** The mails about an account: to verify an address, for a new password, for an invitation, to sign in without one. Meteor's [Accounts.emailTemplates].

    {[ mail = Some (Accounts.Mailer.default ~from:"Acme <no-reply@acme.example>" ()) ]}

    An app that wants one of its own writes it into [web/emails/], with [let view ~url = …], and gives its [mail_to]:

    {[ mail = Some { (Accounts.Mailer.default ~from:Layout.from ()) with verify_email = (fun to_ ~url -> Please_verify.mail_to to_ ~url) } ]} *)

(** To this address, with the link that does it. *)
type template = Fennec_mail.Address.t -> url:string -> Fennec_mail.t

type templates = {
  verify_email : template;
  reset_password : template;
  enroll_account : template;
  login_code : Fennec_mail.Address.t -> code:string -> Fennec_mail.t;  (** the code that is typed in to sign in without a password *)
  login_link : template;
}

(** Those of Fennec, from this address. What the site is called in them is the name in there, [Acme], unless [site_name] says it. *)
val default : ?site_name:string -> from:string -> unit -> templates
