(* Yipchat's whole server: ONE endpoint — the static web root, the live socket (DDP: publications +
   methods), the installable-app files, and the SSR shell the browser hydrates into the live SPA. *)

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the data layer, server side: the live socket and the collections' verbs *)
module Pulse = Fennec.Pulse

(* installable: the generated manifest + service worker. The SW precaches the app's bundle and icons
   (content-addressed: a deploy with any changed asset rolls the cache), serves navigations
   network-first and falls back to the last copy offline — where the client's persisted subscriptions
   (persisted on their own, because the server declares a PWA) bring back the rooms and recent howls, honestly marked offline. *)
let pwa =
  Fennec.Pwa.v "Yipchat" ~theme_color:"#c25b34" ~background_color:"#fbf6ec"
    ~icons:[ Fennec.Pwa.icon ~sizes:"192x192" "/icon-192.png"; Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

let main =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.use
       (Fennec.Pwa.paw pwa ~assets:Assets.lookup
          ~precache:[ "/_apps/den/main.js"; "/_apps/den/main.css"; "/favicon.svg"; "/icon-192.png"; "/icon-512.png" ])
  |> Paw.pipe common
  |> Paw.use (Pulse.serve_ddp ())   (* the live socket: publications + methods *)
  |> Fennec.apps ~head:(Fennec.Pwa.head_html pwa) [ Pages.Routes.den ]

(* runs once at boot, inside the runtime: the seed rooms and the sweep *)
let setup () =
  if Pulse.all Room.collection = [] then
    List.iter
      (fun name -> ignore (Pulse.create Room.collection { Room.id = ""; name; created_at = Unix.gettimeofday (); last_at = 0. }))
      [ "oasis"; "den-building"; "night-howls" ];
  (* presence nobody refreshed is gone *)
  Pulse.Schedule.every 10. ~name:"presence.sweep" (fun () ->
      let cutoff = Unix.gettimeofday () -. Presence.ttl in
      ignore (Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff])))

let () =
  Fennec.serve ~on_start:setup [ main ]
