(** Response finalization applied to every response (dynamic and static), automatically:
    content-encoding negotiation — responses are compressed (gzip/deflate, [Vary], compressible +
    min-size only) when the client accepts it, nothing to configure — strong ETag + conditional 304 (which keeps the cookies of the
    answer), [Date], correct [Content-Length], HEAD and 204 → empty body, and an error status left without a body (a guard's status-only refusal that no
    {!Status_pages} branded) gets ["<code> <reason>"] text.

    {[
      let response = Responder.finalize ~now:(Unix.time ()) ~req response
    ]} *)

(** Re-exports {!Http} for use in the responder's type signatures. *)
module H = Http

(** Finalize [resp] for [req]. [now] is epoch seconds (for [Date] / conditional). *)
val finalize : ?now:float -> req:H.request -> H.response -> H.response
