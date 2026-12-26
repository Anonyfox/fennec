(* ── THE BILLING SEAM — wire your payment provider here ──────────────────────────────────────────────

   Packboard takes no money: "Upgrade to Pro" moves the pack to [Awaiting_provider] (packs.ml) and stops.
   The pack keeps the Free limits until a payment provider confirms — the honest default for an example
   that must run offline. Entitlements are YOURS (plan.ml); the payment rails are the provider's.

   A provider integration (Stripe Billing, Paddle, Lemon Squeezy …) is three moves:

   1. [start] below: create the provider's checkout / subscription session for the pack — put [p.id] in
      its metadata (client reference), success + cancel URLs back to /p/<id>/upgrade — and return
      [Redirect session_url]. apps/door/p/pack_/upgrade.mlx sends the alpha there.
   2. A webhook, web/apps/door/billing/webhook.ml with [let access = public] and a [post]: verify the provider's
      signature ([Paw.Webhook.verify]), read the pack id from the event, and call [Packs.confirm_pro] on
      "subscription active" (and a [Packs.downgrade] of your own on "cancelled": back to Free — the
      boards stay, new ones are refused, exactly as plan.ml words it).
   3. Nothing else: every limit already reads [Pack.plan].

   Never mark a pack Pro from the redirect back — a URL proves nothing; only the signed webhook does. In
   development, flip it by hand: `fennec console`, then [Packs.confirm_pro "<pack id>"]. *)

type next = Redirect of string | Skip

let start (_ : Pack.t) : next = Skip
