(* ── THE PAYMENT SEAM — wire your provider here ──────────────────────────────────────────────────────

   Fennec Supply Co. takes no money: an order is placed as [Awaiting_payment] and the shopkeeper marks it
   paid by hand in the back room (bank transfer, cash at the counter — the honest default for a toy that
   must run offline). A real shop replaces [start] below and nothing else.

   The contract is deliberately narrow — one function, called AFTER the order commits (the stock is
   already held for it):

     start : Order.t -> next
       Redirect url  send the buyer to the provider's hosted page (Stripe Checkout, Mollie, PayPal …)
       Skip          no hosted page — go straight to the order's confirmation (this default)

   A provider integration is three moves:

   1. [start]: create the provider's session for [o.total] cents in your currency (integer cents map
      1:1 onto every provider's minor-unit amount — no float conversion), put [o.id] in its metadata /
      client reference, return [Redirect session_url]. Success and cancel URLs point at /orders/<id>.
   2. A webhook, web/apps/supply/payments/webhook.ml with [let access = public] and a [post]: verify the provider's
      signature ([Paw.Webhook.verify]), read the order id from the event, and call [Transitions.mark_paid] — the
      SAME workflow the back-room button calls, so the paid email and the state machine are shared.
   3. Cancelled / expired sessions: either let the order sit in [Awaiting_payment] (the shopkeeper
      cancels it, which returns the stock) or call [Transitions.cancel] from the webhook.

   Never mark an order paid from the redirect back to /orders/<id> — a URL proves nothing; only the
   provider's signed webhook does. *)

type next = Redirect of string | Skip

let start (_ : Order.t) : next = Skip
