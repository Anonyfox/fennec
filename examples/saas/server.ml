(* Packboard — the whole server. TWO endpoints:

     web   the marketing face (apps/site: the pitch, the pricing) — public, static, indexable;
     app   the product (app.localhost in development): sign-in and signup, the invite link, onboarding,
           the settings pages (apps/door, plain forms), and under /p the live board (apps/tool).

   The tenancy guard (Scoped.paw) owns every /p/<pack>/… route: a pack you aren't in is a 404 — never a
   403, which would confirm it exists. The alpha's pages additionally ask the ONE policy for
   pack.manage. The live board's reads are the files in web/publications, each of which asks for the
   pack first; its writes are the methods in web/methods.

     route                               guest        scout     builder   alpha     not in the pack
     /login /signup /invite/<token>       ✓            ✓         ✓         ✓         ✓
     /  /new  /me                         → sign in    ✓         ✓         ✓         ✓
     /p/<pack>  /b/<board>  /members      → sign in    ✓         ✓         ✓         404
     /p/<pack>/settings /upgrade /danger  → sign in    403       403       ✓         404
     board methods (move, add, edit …)    refused      refused   ✓         ✓         "Not found" *)

module Pulse = Fennec.Pulse

let web = Fennec.endpoint "web" [ Routes.site ]

let app = Fennec.endpoint "app" ~hosts:[ "app.localhost" ] ~around:[ Scoped.paw ] [ Routes.tool; Routes.door ]

(* runs once at boot: link every workflow (the feed's reactions, the Monday cron), the presence
   sweep — and, in development only, the demo packs (seed/demo.ml) *)
let setup () =
  Pulse.Schedule.every 15. ~name:"presence.sweep" (fun () ->
      let cutoff = Pulse.Schedule.now () -. Presence.ttl in
      ignore (Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff])));
  if Fennec.is_dev then Demo.seed ()

let () =
  Fennec.serve ~on_start:setup [ web; app ]
