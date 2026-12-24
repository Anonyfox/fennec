(* One order of a certificate, as ACME (RFC 8555) has it: the account, the order, the proof that one has the name, and the
   certificate. {!Acme} orders with it when there is a need. It is public for the test against a real server of that kind. *)

(** Why there is no certificate. *)
type failure = {
  why : string;  (** in words, for whoever reads the log *)
  checked : bool;  (** the authority has looked for the proof and not found it. It allows only a few of these in an hour. *)
  again_in : float option;  (** not before so many seconds, as it says itself *)
}

(** What an exception on the way to a certificate says. *)
val failure : exn -> failure

(** [obtain … ~show name] is a certificate for this name: its private key in PEM, and after it the certificate with those that lead to
    the authority.

    The authority finds the proof by itself, in one of two ways. [show text] is called with what there has to be at
    [http://NAME/.well-known/acme-challenge/TOKEN], where the token is what the text begins with, up to the first full stop. With
    [~dns] it is a TXT record instead: that is called with its name and value, and gives what removes it again. A name with a wildcard
    can only be proven like this.

    Nothing takes longer than a minute or so. Of what goes wrong nothing is raised.
    @param directory where the authority says what it has, such as {!Acme.letsencrypt_prod}
    @param account_key who orders, an RSA key: an account is made for it when there is none
    @param authenticator whom to take for the authority, else whom the system trusts *)
val obtain :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?authenticator:X509.Authenticator.t ->
  ?dns:(name:string -> value:string -> unit -> unit) ->
  directory:string ->
  account_key:X509.Private_key.t ->
  ?email:string ->
  show:(string -> unit) ->
  string ->
  (string, failure) result
