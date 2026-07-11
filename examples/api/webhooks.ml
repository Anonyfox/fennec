(* Outbound webhooks — the app's effect VERB (the same shape as the framework's own Mail bridge):
   [emit] records the intent in the effects outbox; the registered deliverer (the outbox's resident
   worker, off every request path) POSTs it SIGNED. At-least-once delivery × the intent id as the
   consumer's idempotency key (the X-Trails-Delivery header) = the honest exactly-once story; a
   delivery that keeps failing dead-letters at the outbox's poison cap — stated, not hidden.

   The signature is Paw.Webhook.sign over the RAW body — the exact counterpart of the
   Paw.Webhook.verify a consumer runs, so the two ends can never drift. *)

module Outbox = Fennec_pulse_workflow.Outbox
module Bson_json = Fennec_mongo_bson_json.Bson_json

(* the outbound network capability, captured ONCE at boot (Fennec.serve ~on_start hands the server's
   [net]) — the same capture-at-boot seam the framework's Mail/Accounts transports use. Fail-closed
   until then: a delivery before boot completes is a handler failure → retried next tick. *)
let _net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t option ref = ref None
let boot ~net = _net := Some (net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)

(* one click event, as the consumer receives it (the raw body the signature covers) *)
let event_body ~(trail : Trail.t) ~(referrer : string) ~(at : string) : string =
  Bson_json.to_relaxed_string
    (Bson.doc
       [ ("event", Bson.str "click"); ("slug", Bson.str trail.Trail.slug); ("url", Bson.str trail.url);
         ("clicks", Bson.int trail.clicks); ("referrer", Bson.str referrer); ("at", Bson.str at) ])

(* owe one signed delivery to [hook] — never awaited, never on a request path *)
let emit ~(hook : Hook.t) ~(body : string) : unit =
  Outbox.enqueue ~kind:"webhook"
    ~payload:
      (Bson.doc
         [ ("url", Bson.str hook.Hook.url); ("secret", Bson.str hook.secret); ("body", Bson.str body);
           ("at", Bson.str (Stamp.now ())) ])

(* the deliverer: sign over the raw body, POST, and let the outbox's retry/poison protocol handle the
   rest — any non-2xx (and any transport error) is a raise, i.e. "retry me next tick". *)
let () =
  Outbox.register ~kind:"webhook" (fun ~id payload ->
      let g k = Option.value (Bson.get_string payload k) ~default:"" in
      let net = match !_net with Some n -> n | None -> failwith "webhook transport not booted yet" in
      let body = g "body" in
      let headers =
        [ ("content-type", "application/json");
          ("x-trails-signature", Paw.Webhook.sign ~secret:(g "secret") body);
          ("x-trails-delivery", id); (* the consumer's idempotency key — at-least-once made harmless *)
          ("x-trails-timestamp", g "at") ]
      in
      let r = Paw.Https_client.request ~net ~meth:"POST" ~headers ~body (g "url") in
      if r.Paw.Https_client.status < 200 || r.status >= 300 then
        failwith (Printf.sprintf "webhook %s answered %d" (g "url") r.status))
