(** Brute-force throttle for the account auth methods ([login], [createUser]). A token bucket per
    (rule, key): each holds up to [max_attempts] tokens, refilled at [max_attempts / window]
    tokens/sec, and one attempt spends one token. Mirrors Meteor's [DDPRateLimiter] defaults — 5
    attempts / 10 s — but keys on BOTH the client IP and the login selector (account), so neither a
    single IP spraying many accounts nor many IPs hammering one account can grind the password path.
    A client with IPv6 counts as its network, {!Paw.Ip.counts_as}: it has 2^64 addresses to take turns with.

    This is deliberately distinct from {!Rate_limit} (the HTTP middleware): that keys only on the
    socket peer and throttles the WebSocket {e upgrade}, whereas every login [method] travels over one
    long-lived DDP connection — so the middleware never sees individual attempts. It also cannot key
    on the account selector. Thread-safe across the server's worker domains; a gated GC sweep evicts
    fully-recovered buckets so the table can't grow one entry per spoofed key forever.

    Pairs with the account-enumeration timing defense in [login_with_password_completion]: throttling
    keys on the {e selector string} (not on whether a user exists), so a missing and a present account
    are rate-limited identically — the throttle is not an existence oracle. *)

(** A limiter: its rules and the token buckets per selector key. *)
type t

(** A single rule: [max_attempts] tokens that refill fully over [window] seconds. *)
type limit

(** [limit ~max_attempts ~window] is [max_attempts] attempts per [window] seconds. Raises
    [Invalid_argument] if [max_attempts <= 0] or [window <= 0.]. *)
val limit : max_attempts:int -> window:float -> limit

(** Meteor's default for the auth methods: 5 attempts per 10 seconds. *)
val default_login : limit

(** Default signup throttle: 5 createUser calls per 10 seconds. *)
val default_create_user : limit

(** Default for the codes of a second factor: five wrong ones at once, and then one every three minutes. *)
val default_code : limit

(** Default for mails to one address, or about one account: three at once, and then one every five minutes. *)
val default_mail : limit

(** Default for mails that one client asks for, to whomever: twenty at once, and then one every 45 seconds. *)
val default_mail_from : limit

(** [make ()] builds the limiter. [enabled] (default [true]) gates
    the whole thing — [false] makes every check pass (an escape hatch / "off" switch). [login],
    [create_user], [code], [mail] and [mail_from] default to {!default_login} and so on. [now]
    overrides the clock (for tests). A caller whose IP [exempt] approves is never charged (default: none is). *)
val make :
  ?now:(unit -> float) ->
  ?enabled:bool ->
  ?exempt:(string -> bool) ->
  ?login:limit ->
  ?create_user:limit ->
  ?code:limit ->
  ?mail:limit ->
  ?mail_from:limit ->
  unit ->
  t

(** [allowed t ~key rule] charges [key] one attempt under a rule of your own; [Error retry_after] as with {!login_allowed}. A
    key has one rule, the first that it was charged with.
    {[ match allowed t ~key:("howl " ^ user) (limit ~max_attempts:10 ~window:60.) with Ok () -> howl () | Error seconds -> wait seconds ]} *)
val allowed : t -> key:string -> limit -> (unit, int) result

(** [login_allowed t ~ip ~account] charges one login attempt against the per-account bucket and, when
    [ip] is known, the per-IP bucket. [Ok ()] spends one token from each; [Error retry_after] (seconds,
    [>= 1]) means a bucket was empty and {e nothing} was spent — a throttled attempt does not deplete
    the other dimension's budget. [account] is any stable key for the selector (e.g. ["email:ada@x"]). *)
val login_allowed : t -> ip:string option -> account:string -> (unit, int) result

(** [code_allowed t ~account] charges the account one code of its second factor, before it is looked at. It is the account that counts and
    not the address: whoever gets this far has the password, and may come from many places. Say {!code_fitted} when the code was right. *)
val code_allowed : t -> account:string -> (unit, int) result

(** A code was right: the count of the wrong ones begins anew. *)
val code_fitted : t -> account:string -> unit

(** [mail_allowed t ~ip ~account] charges one mail that a visitor asks for, against whom it goes to and against the client, as
    {!login_allowed}. What the app sends by itself is not counted. *)
val mail_allowed : t -> ip:string option -> account:string -> (unit, int) result

(** [create_user_allowed t ~ip] charges one signup against the per-IP bucket (a shared fail-closed
    bucket when [ip] is unknown). [Error retry_after] when throttled. *)
val create_user_allowed : t -> ip:string option -> (unit, int) result
