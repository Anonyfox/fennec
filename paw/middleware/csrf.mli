(** CSRF protection (Dream.csrf-grade). A per-session secret guards state-changing requests.
    {!token} returns a value that is MASKED fresh each render (BREACH-safe), carries an
    EXPIRY, and is HMAC-signed with the app secret; {!verify} returns a distinguishable
    {!outcome}; {!make} rejects unsafe requests whose token isn't [Ok]. Constant-time
    throughout. Requires {!Session.make} earlier in the pipeline.

    {[
      (* gate unsafe methods *)
      Endpoint.pipe
        [ Session.make ~secret ();
          Csrf.make ~secret () ]

      (* mint a token to embed in a form — secret comes from the paw, not the call site *)
      let tok = Csrf.token conn
    ]} *)

(** Why a token did or didn't validate. [Expired]/[Wrong_session] occur in normal use (an
    aged-out form or session); [Invalid] indicates a bad signature or forged payload. *)
type outcome = Ok | Expired | Wrong_session | Invalid

(** A fresh, embeddable token, valid for [valid_for] seconds (default 3600); mints the session secret
    on first use. The signing secret is read from the conn (stashed by {!make}), so a form-render is
    just [token conn]; pass [~secret] only to override or when calling without the paw in scope. *)
val token : ?secret:string -> ?valid_for:float -> Conn.t -> string

(** [Some] a token when the conn can mint one (the Csrf + Session paws ran), else [None] — a form
    renderer embeds a CSRF field only when CSRF is active, without raising. *)
val token_opt : ?valid_for:float -> Conn.t -> string option

(** Validate a submitted token against the app [secret] and the session secret. *)
val verify : secret:string -> Conn.t -> string -> outcome

(** The CSRF paw: verify the token on unsafe methods (from the [header] or a body [field]),
    answer 403 unless it is [Ok], decline on [safe] methods. [secret] defaults to the app secret's
    CSRF key (resolved as {!Session.make}'s; production needs [FENNEC_SECRET], see {!Secret}). *)
val make :
  ?secret:string -> ?field:string -> ?header:string -> ?safe:string list -> unit -> Pipeline.t
