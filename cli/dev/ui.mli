(** The dev-server terminal: a quiet event log + one live "current problems" region.

    Two zones. The {b event log} appends one calm line per real event (a rebuild, a reload) and
    flows into real scrollback. The {b problem region} is a single block pinned at the bottom that
    always shows the CURRENT outstanding compile problems — repainted in place, so an error from
    file A survives an edit to file B and only clears when A is actually fixed (not when a newer
    event scrolls it away). On a non-interactive sink (pipe/CI) the same information is printed as
    plain append lines with no cursor control.

    The supervisor is the sole writer to the terminal (it captures the server's output and relays
    it through {!app}), so the live region is never corrupted by interleaving. *)

(** The mutable terminal UI state: the output sink, terminal capabilities, stored URLs,
    and the current problem region contents. *)
type t

(** Severity of a one-off {!notice} line. *)
type level = Info | Warn | Error

(** Create a UI. [out] defaults to stdout (flushed); [caps] defaults to {!Tty.detect}. Both are
    injectable so the renderer is unit-testable against a buffer with fixed capabilities. *)
val create : ?out:(string -> unit) -> ?caps:Tty.t -> unit -> t

(** Print the startup header. *)
val start : t -> unit

(** When this UI was made, which is when fennec was started. *)
val began : t -> float

(** What is being done, since when, and how far it is. *)
type work = { what : string; since : float; steps : unit -> Dune_progress.steps option }

(** The line about it, for an interactive terminal only: ["· building · 12s · 164 of 612 steps"]. Say it as often as you
    like: it is drawn when it reads differently, four times a second at most, and [None] takes it away without a trace. *)
val working : t -> work option -> unit

(** From now on each wait of {!Command} shows this as what is being done, since fennec was started. *)
val meanwhile : t -> string -> unit

(** The same for one piece of work of a command that has no UI of its own: the line is gone when it is done. *)
val during : string -> (unit -> 'a) -> 'a

(** First server up: print the named clickable dev URL(s) ([(name, url)] pairs), the host-routed
    [gateway] URL (prod-identical selection), how long it took since fennec was started, and the watched
    [dir]. Idempotent — only the first call prints, so a server restart doesn't reprint. *)
val ready :
  t -> urls:(string * string) list -> gateway:string -> backend:string option -> dir:string -> unit
(** [backend] is the resolved data backend (from MONGO_URL), shown as a [data →] line in the cascade. *)

(** A backend rebuild that restarted the server (the page will full-reload). *)
val rebuilt : t -> trigger:string list -> ms:float option -> unit

(** A client change that triggers a full page reload. *)
val reloaded : t -> trigger:string list -> ms:float option -> unit

(** A CSS-only change, hot-swapped without a reload. *)
val restyled : t -> trigger:string list -> ms:float option -> unit

(** A failed build: parse [raw] (dune's diagnostic text) into the persistent problem region.
    [serving] indicates a last-good server is still up. Any successful build ({!rebuilt} /
    {!reloaded} / {!restyled} / {!ready} / {!resolved}) clears the region. *)
val failed : t -> raw:string -> trigger:string list -> serving:bool -> unit

(** A green build that produced no server/asset change — e.g. reverting a typo to a byte-identical
    artifact. If a problem region was showing it's now fixed: clear it and print a brief "resolved"
    line. A no-op when there was nothing outstanding (so genuine no-op builds stay silent). This is
    what keeps the panel from sticking after a fix that dune rebuilds to the same bytes. *)
val resolved : t -> ms:float option -> unit

(** Inline test results after a green settle. [passed] and [failed] are assertion counts;
    [libs] is how many libraries' runners re-ran; [ms] is the wall-clock for all runners. *)
val tested : t -> passed:int -> failed:int -> libs:int -> ms:float -> unit

(** What the compilers say of files that a good build has accepted: each with its place, once. *)
val warned : t -> Diagnostics.problem list -> unit

(** A one-off notice (worker fallback, dune respawn, port-in-use, give-up). *)
val notice : t -> level -> string -> unit

(** Relay a line the dev server itself printed (the user's app logs), kept above the region. *)
val app : t -> string -> unit

(** Render one finished HTTP request. Ambient traffic (2xx–4xx) is a dim, status-coloured line shown
    only in the interactive view; an error (the funnel set [error], or any 5xx) is a prominent red line
    plus its message, shown in every mode so a piped agent sees runtime failures. Always append-only. *)
val http : t -> Paw.Access.t -> unit

(** {1 Console prompt (dev --console)}

    Under [dev --console] an interactive REPL prompt is pinned as the bottom-most line; every other
    line ({!app}, {!http}, build events, the problem region) streams ABOVE it, so the dev feed and the
    REPL coexist in one terminal. No-ops in the plain (piped) view. *)

(** (Re)draw the input line [line] with the cursor before its byte [cursor]. *)
val set_prompt : t -> string -> cursor:int -> unit

(** Freeze the current input line into the scrollback (on Enter), then clear it; the caller draws the
    next empty prompt with {!set_prompt}. *)
val commit_prompt : t -> unit

(** Clean-shutdown sign-off with a terse session summary. *)
val stopped : t -> unit
