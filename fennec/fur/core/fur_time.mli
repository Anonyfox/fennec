(** Format a timestamp for a page — as a date, a clock time, "3 days ago", an ISO or RSS date — and parse
    a typed date back ([Fur.Time]). An instant is a float of seconds since the Unix epoch (what
    {!Fur.now}, [Unix.gettimeofday] and every stored [_at] field hold), formatted and parsed in UTC by
    pure arithmetic. No [Unix] and no clock library, so the server's first paint and the browser's live
    update print the same text.

    {[ <time datetime=(Fur.Time.iso m.at)>{Fur.Time.clock m.at}</time>
       Fur.Time.ago ~now:(Fur.now ()) deal.touched_at   (* "yesterday" *)
       let since = Fur.now () -. Fur.Time.days 7 ]} *)

(** {1 Spans} — seconds, for arithmetic on instants. *)

(** [minutes 5] is [300.] *)
val minutes : int -> float

(** [hours 2] is [7200.] *)
val hours : int -> float

(** [days 7]: a week *)
val days : int -> float

(** {1 Formatting} — every one in UTC. *)

(** ["2026-12-20"]: the calendar day, also what a [<input type="date">] holds. *)
val date : float -> string

(** ["14:05"] *)
val clock : float -> string

(** ["2026-12-20 14:05"] *)
val datetime : float -> string

(** ["Dec 20, 14:05"] *)
val short : float -> string

(** ["December 20, 2026"] *)
val long : float -> string

(** ["2026-12-20T14:05:09Z"]: for [<time datetime=…>], JSON-LD and feeds. *)
val iso : float -> string

(** ["Sun, 20 Dec 2026 14:05:09 GMT"]: RSS [pubDate], HTTP dates. *)
val rfc822 : float -> string

(** ["today"], ["yesterday"], ["5 days ago"]: calendar days between the two instants. A [t] after
    [now] is ["today"]. *)
val ago : now:float -> float -> string

(** {1 Parsing} *)

(** [parse "2026-12-20"] / ["2026-12-20 14:05"] / ["2026-12-20T14:05:09Z"]: the instant (a bare date is
    its midnight UTC), or [None] for anything that is not a real calendar day and time, such as
    ["2026-02-29"] or ["2026-12-20 24:00"]. This is the check a due-date field needs. *)
val parse : string -> float option

(** {1 The calendar} *)

(** [(year, month 1–12, day 1–31)] of an instant. *)
val civil : float -> int * int * int

(** The day of the week, [0] = Monday … [6] = Sunday. *)
val weekday : float -> int

(** ["January"] … ["December"]; index with [month - 1]. *)
val month_names : string array

(** ["Monday"] … ["Sunday"]; index with {!weekday}. *)
val weekday_names : string array

(** [days_in_month 2028 2] is [29]: of a year and a month from 1 to 12. *)
val days_in_month : int -> int -> int
