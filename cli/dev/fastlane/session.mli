(** Per-session feedback for several agents on one dev server: each hears ITS findings as a delta
    (new in full, already-heard as one line, gone as "fixed") and others' as one "not yours" line.
    State is kept under the journal dir, keyed by the harness's session id; no id = the anonymous
    session, which owns everything (single-agent behaviour). *)

(** The feedback text for [session] given a verdict's [summary] and attributed [findings]; records
    what the session has now heard. A verdict with no findings, to a session that heard none, is
    [summary] unchanged. *)
val answer : dir:string -> session:string option -> summary:string -> findings:Finding.t list -> string

(** The stop gate: [Some reason] when [session]'s own edits left findings in the verdict [event_id]
    and its stop was not already blocked at that verdict (block once; then let it stop). *)
val gate : dir:string -> session:string -> event_id:int -> findings:Finding.t list -> string option
