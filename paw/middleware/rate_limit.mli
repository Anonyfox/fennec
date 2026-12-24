(** Token-bucket rate limiting. Each client key holds up to [capacity] tokens, refilled at
    [per_second] tokens/sec; each request spends one. An empty bucket answers [429] with a
    [Retry-After]. Thread-safe across the server's worker domains.

    {[
      Endpoint.pipe_matched [ Rate_limit.make ~capacity:100 ~per_second:10. () ]
    ]} *)

(** [make ?key ?capacity ?per_second ?now ?deny ()] builds the limiter. [key] identifies the client
    (default: the peer's address, of IPv6 its network, {!Ip.counts_as}, else the first [X-Forwarded-For]
    hop, else a single shared bucket — fail-closed); [capacity] is the burst size (default 100);
    [per_second] the sustained refill rate (default 10); [now] overrides the clock (for tests). [deny retry_after] renders the refusal —
    the default answers [429] plain text + [Retry-After]; a JSON API overrides it to answer in its
    own error envelope (keep the [Retry-After] header — the seconds are the argument). *)
val make :
  ?key:(Conn.t -> string) ->
  ?capacity:int ->
  ?per_second:float ->
  ?now:(unit -> float) ->
  ?deny:(int -> Conn.t -> Conn.t) ->
  unit ->
  Pipeline.t
