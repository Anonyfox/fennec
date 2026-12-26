(* Packboard — the whole server. TWO endpoints:

     web   the marketing face (apps/site: the pitch, the pricing) — public, static, indexable;
     app   the product (app.localhost in development): sign-in and signup, the invite link, onboarding,
           the settings pages (apps/door, plain forms), and under /p the live board (apps/tool).

   The layouts around /p/<pack>/… ask for the pack first: one you aren't in is a 404 — never a
   403, which would confirm it exists. The live board's reads are the files in web/publications, each of which asks for the pack
   first; its writes are the methods in web/methods, whose workflows ask what a scout, a builder and an alpha may.
   `fennec routes` says who may open what. *)

module Pulse = Fennec.Pulse

let web = Fennec.endpoint "web" [ Routes.site ]

let app = Fennec.endpoint "app" ~hosts:[ "app.localhost" ] [ Routes.tool; Routes.door ]

(* runs once at boot: link every workflow (the feed's reactions, the Monday cron), the presence
   sweep — and, in development only, the demo packs (seed/demo.ml) *)
let setup () =
  Pulse.Schedule.every 15. ~name:"presence.sweep" (fun () ->
      let cutoff = Pulse.Schedule.now () -. Presence.ttl in
      ignore (Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff])));
  if Fennec.is_dev then Demo.seed ()

let () =
  Fennec.serve ~on_start:setup [ web; app ]
