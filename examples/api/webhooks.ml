(* Outbound webhooks — the app's effect VERB (the same shape as the framework's own Mail bridge):
   [emit] records the intent in the effects outbox; the registered deliverer (the outbox's resident
   worker, off every request path) POSTs it SIGNED. At-least-once delivery × the intent id as the
   consumer's idempotency key (the X-Trails-Delivery header) = the honest exactly-once story; a
   delivery that fails is tried again, with growing pauses, for three days.

   The signature is Paw.Webhook.sign over the RAW body — the exact counterpart of the
   Paw.Webhook.verify a consumer runs, so the two ends can never drift. *)

module Bson_json = Burrow_core.Ejson

(* one click event, as the consumer receives it (the raw body the signature covers) *)
let event_body ~(trail : Trail.t) ~(referrer : string) ~(at : string) : string =
  Bson_json.to_relaxed_string
    (Bson.doc
       [ ("event", Bson.str "click"); ("slug", Bson.str trail.Trail.slug); ("url", Bson.str trail.url);
         ("clicks", Bson.int trail.clicks); ("referrer", Bson.str referrer); ("at", Bson.str at) ])

(* one owed delivery: where, signed with what, the raw body, when *)
module Delivery = struct
  type t = { url : string; secret : string; body : string; at : string } [@@deriving model]
end

(* the deliverer: sign over the raw body, POST, and let the outbox handle the rest — any non-2xx (and
   any transport error) is a raise, i.e. "try me again later". Several go beside each other: a consumer
   who is slow holds up none of the others. *)
let delivery =
  Fennec.Pulse.Outbox.define ~at_once:8 "webhook" Delivery.codec (fun ~id { Delivery.url; secret; body; at } ->
      let net = Fennec.net () in
      let headers =
        [ ("content-type", "application/json");
          ("x-trails-signature", Paw.Webhook.sign ~secret body);
          ("x-trails-delivery", id); (* the consumer's idempotency key — at-least-once made harmless *)
          ("x-trails-timestamp", at) ]
      in
      (* the address is a user's: it must not lead to what only this server can reach. On a developer's machine the consumer is there too *)
      let r = Paw.Https_client.request ~net ~public:(not Fennec.is_dev) ~meth:"POST" ~headers ~body url in
      if r.Paw.Https_client.status < 200 || r.status >= 300 then failwith (Printf.sprintf "webhook %s answered %d" url r.status))

(* owe one signed delivery to [hook] — never awaited, never on a request path *)
let emit ~(hook : Hook.t) ~(body : string) : unit =
  Fennec.Pulse.Outbox.send delivery { Delivery.url = hook.Hook.url; secret = hook.secret; body; at = Stamp.now () }
