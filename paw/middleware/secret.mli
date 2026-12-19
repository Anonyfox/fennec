(** The app's one signing secret: [FENNEC_SECRET] (legacy [FENNEC_ACCOUNTS_SECRET] still honoured).

    Production {b requires} it (at least 16 bytes, the same on every replica): {!base} raises
    [Invalid_argument] naming the variable, so a paw built at startup fails the boot at once rather
    than logging every user out on each deploy. In dev (bytecode, or [FENNEC_ENV=development]) an
    unset secret is an ephemeral one, stable for the process; [fennec dev] exports a stable
    per-project secret. {!Session.make} and {!Csrf.make} default to keys derived from it. *)

(** ["FENNEC_SECRET"]. *)
val env : string

(** The base secret, resolved once per process (see above for the rules). *)
val base : unit -> string

(** [derive purpose] — a 32-byte key for one purpose (HMAC-SHA256 of {!base}): distinct per purpose, so
    one key leaking reveals nothing about the others. *)
val derive : string -> string
