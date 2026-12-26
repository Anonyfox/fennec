(* Schedule — recurring jobs ([@cron] / [@every]) that run AT-MOST-ONCE across horizontally-scaled
   replicas (one that is broken off by the end of its server has done nothing, and gives its turn back), via a lock-free unique-insert claim on (job, slot) in the internal [_fennec_cron]
   collection (see the .ml header for the full protocol). The reactions ppx emits {!every} / {!cron}
   from the annotations; {!start} forks the resident loop at boot; {!tick} is the pure-driveable pass
   tests use. *)

val every : float -> name:string -> (unit -> unit) -> unit
(** Register a job that runs every [seconds] (cluster-wide at-most-once per slot). The ppx emits this
    from [\[@every\]]. *)

val cron : string -> name:string -> (unit -> unit) -> unit
(** Register a job on a 5-field crontab expression (minute hour dom month dow, UTC; supports [*],
    ranges, steps, lists, Sunday as 0 and 7, and the standard dom/dow either-matches quirk). The ppx emits this from
    [\[@cron\]]. Raises [Invalid_argument], at registration, on an expression that is malformed or can never fire
    (hour 24, the 30th of February). *)

val start : sw:Eio.Switch.t -> clock:'a Eio.Time.clock -> unit
(** Fork the resident scheduler fiber into the server's switch at boot. A no-op when no jobs are
    registered, so an app without [\[@cron\]]/[\[@every\]] pays nothing. *)

val tick : Fennec_data.collection -> now:float -> unit
(** One due-check pass at [now] over the claim collection — the loop body, exposed so tests drive the
    scheduler deterministically (time is an argument, no fiber needed). *)

val run_due : now:float -> unit
(** Test a cron job at a given time: {!tick} over the app's own claim collection (the one the resident
    loop uses) — run every job due at [now], exactly as the server would at that instant. A test freezes time with it — boot the data
    layer, then [run_due ~now:(day 30)] — no fiber, no sleeping. *)

val now : unit -> float
(** The current time AS THE CODE RUNNING SEES IT: inside a job, the time of the tick that started it (so
    a test-driven {!run_due} [~now] freezes the clock for the job's own comparisons too); inside {!as_of},
    that moment; anywhere else, the wall clock. Stamp records and compare times with this, never
    [Unix.gettimeofday] — then a job, a replay and a test all agree on when things happened. *)

val as_of : float -> (unit -> 'a) -> 'a
(** [as_of t f] runs [f] as of the moment [t]: everything inside that asks {!now} — the workflows it
    calls, the reactions they trigger, the timestamps they write — sees [t]. Write a believable history
    (a demo seed whose notes are spread over the past weeks), backfill, or set a test's scene at a given
    day. Per fiber: nothing served meanwhile sees the pinned time. *)

(** The outcome of one claim attempt — the at-most-once primitive, exposed with {!claim_in} so tests
    exercise the protocol directly. *)
type claim = Claimed | Taken | Failed

val claim_in : Fennec_data.collection -> job:string -> slot:int -> at:int -> claim
(** Try to claim (job, slot) by a unique insert — exactly one replica's attempt returns [Claimed];
    the unique (job, slot) index turns the rest into [Taken]. *)

val cron_matches : string -> float -> bool
(** Does the expression fire at unix time [t] (interpreted UTC)? For tests. *)

val job_names : unit -> string list
(** The names of all registered jobs — diagnostics, and the wiring manifest's proof that a workflow
    module nothing references was still force-linked. *)

val reset : unit -> unit
(** Clear the registry (tests; a future hot-reload). *)
