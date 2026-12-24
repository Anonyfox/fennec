(** Password hashing and policy primitives for Accounts.

    The high-level account/session operations remain on {!Fennec.Accounts}: [create_user],
    [login_with_password], and [set_password]. This module owns the reusable password-specific
    pieces those flows need: secure hashers and deterministic password policy checks.

    {[
      let hasher = Accounts_password.password_hasher () in
      let stored = hasher.hash ~password:"correct horse battery staple" in
      let ok = hasher.verify ~password:"correct horse battery staple" ~hash:stored in
      match Accounts_password.validate ~policy:Accounts_password.strict_policy "weak" with
      | Ok () -> ignore ok
      | Error errs -> prerr_endline (Accounts_password.describe_errors errs)
    ]} *)

(** A password hasher.

    Production applications can provide an Argon2id/scrypt/bcrypt hasher with this shape. Fennec's
    built-in hasher is dependency-light PBKDF2-HMAC-SHA256.

    A sign-in that succeeds replaces a hash that is not [is_current] by a new one of the same password. So hashes that
    come from elsewhere need somebody who can verify them, and nothing else:
    {[
      let ours = Accounts_password.password_hasher () in
      let verify ~password ~hash =
        if String.starts_with ~prefix:"$2" hash then My_bcrypt.verify password hash else ours.verify ~password ~hash
      in
      { ours with verify }
    ]} *)
type hasher = {
  hash : password:string -> string;
  verify : password:string -> hash:string -> bool;
  is_current : hash:string -> bool;  (** as [hash] makes them now: in the same way, and with as much work *)
}

(** Built-in PBKDF2-HMAC-SHA256 hasher.

    [iterations] defaults to [600_000] (the OWASP-2023 floor for PBKDF2-HMAC-SHA256). The count is
    encoded in each hash ([pbkdf2-sha256$iterations$salt$derived]), so you can raise it at any time: an
    old hash can still be verified, and the next sign-in of its account makes it anew. *)
val password_hasher : ?iterations:int -> unit -> hasher

(** What [iterations] is when nothing says otherwise. Process-global; [Fennec_testing.run] lowers it, so a test that signs up ten
    people does not spend a second on it. Leave it alone anywhere else. *)
val default_iterations : int Atomic.t

(** Alias for callers that prefer the shorter noun. *)
val hasher : ?iterations:int -> unit -> hasher

(** Where the built-in hasher runs its key stretch (0.1–0.5 s of CPU at the default count). The default
    runs it inline; [Fennec.serve] installs a worker-domain pool so a sign-in never stalls the
    request domain. Process-global. *)
val set_runner : ((unit -> string) -> string) -> unit

(** Password policy validation errors. *)
type validation_error =
  | Too_short of int
  | Too_long of int
  | Missing_lowercase
  | Missing_uppercase
  | Missing_digit
  | Missing_symbol
  | Contains_email
  | Contains_username
  | Banned

(** Human-readable validation error text. *)
val string_of_validation_error : validation_error -> string

(** Concatenate validation errors into one user-facing sentence. *)
val describe_errors : validation_error list -> string

(** Password policy.

    The record is public so applications can inspect it, but construct values through {!policy},
    {!default_policy}, or {!strict_policy} to keep invariants checked. *)
type policy = {
  min_length : int;
  max_length : int option;
  require_lowercase : bool;
  require_uppercase : bool;
  require_digit : bool;
  require_symbol : bool;
  reject_email : bool;
  reject_username : bool;
  banned : string list;
}

(** Build a policy.

    Defaults are intentionally humane: minimum 8 characters, maximum 1024 characters, reject the
    submitted email/username when provided, reject a small built-in list of common bad passwords, and
    do not require character-class gymnastics. Raises [Invalid_argument] for impossible bounds. *)
val policy :
  ?min_length:int ->
  ?max_length:int option ->
  ?require_lowercase:bool ->
  ?require_uppercase:bool ->
  ?require_digit:bool ->
  ?require_symbol:bool ->
  ?reject_email:bool ->
  ?reject_username:bool ->
  ?banned:string list ->
  unit ->
  policy

(** Default password policy. *)
val default_policy : policy

(** Stricter ready-made policy: 12+ chars with lowercase, uppercase, digit, and symbol. *)
val strict_policy : policy

(** Validate a password against a policy.

    [email] and [username] are optional because not every flow has them. They are normalized with
    trimming/lowercasing before substring checks. *)
val validate :
  ?email:string ->
  ?username:string ->
  ?policy:policy ->
  string ->
  (unit, validation_error list) result

(** [true] when {!validate} accepts the password. *)
val is_valid : ?email:string -> ?username:string -> ?policy:policy -> string -> bool
