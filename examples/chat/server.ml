(* Yipchat's whole server: ONE endpoint — the static web root, the live socket (DDP: publications +
   methods), the installable-app files, and the SSR shell the browser hydrates into the live SPA.
   `fennec dev` discovers THIS file because it calls Fennec.serve. *)

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the data layer, server side: the live socket, publications, the collections' verbs *)
module Pulse = Fennec_pulse_app

(* installable: the generated manifest + service worker. The SW precaches the app's bundle and icons
   (content-addressed: a deploy with any changed asset rolls the cache), serves navigations
   network-first and falls back to the last copy offline — where the client's persisted subscriptions
   (persisted on their own, because the server declares a PWA) bring back the rooms and recent howls, honestly marked offline. *)
let pwa =
  Pwa.v "Yipchat" ~theme_color:"#c25b34" ~background_color:"#fbf6ec"
    ~icons:[ Pwa.icon ~sizes:"192x192" "/icon-192.png"; Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

let main =
  Paw.endpoint ~name:"web" ~hosts:[ "*" ] ()
  |> Paw.use
       (Pwa.paw pwa ~assets:Assets.lookup
          ~precache:[ "/_apps/den/main.js"; "/_apps/den/main.css"; "/favicon.svg"; "/icon-192.png"; "/icon-512.png" ])
  |> Paw.pipe common
  |> Paw.use (Pulse.serve_ddp ())   (* the live socket: publications + methods *)
  |> Paw.app (Fur_ssr.handler ~styles:Yip_styles.css ~head_extra:(Pwa.head_html pwa) ~mounts:[ Den_app.Routes.mount ])

(* the room a subscription is for: its first param *)
let room_of = function Bson.String r :: _ -> r | _ -> ""

(* runs once at boot, inside the runtime: what clients may subscribe to, the seed rooms, the sweep *)
let setup () =
  Pulse.publish Room.collection ~sort:Room.([%sort name asc]);
  (* a room's history is a WINDOW — the newest [n] (the subscription's second param); "load older" is
     the same subscription with a bigger n *)
  Pulse.publish Message.collection ~name:"room.messages"
    ~where:(fun ~user_id:_ params -> let r = room_of params in Message.([%q room = r]))
    ~sort:Message.([%sort at desc, id desc])
    ~limit:(function [ _; Bson.Int n ] -> max 1 (min n 500) | _ -> 50);
  (* each fox gets only their OWN read stamps (none when signed out) *)
  Pulse.publish Read.collection
    ~where:(fun ~user_id _ -> let u = Option.value user_id ~default:"-" in Read.([%q user = u]));
  Pulse.publish Presence.collection ~name:"room.presence"
    ~where:(fun ~user_id:_ params -> let r = room_of params in Presence.([%q room = r]));
  if Pulse.all Room.collection = [] then
    List.iter
      (fun name -> ignore (Pulse.create Room.collection { Room.id = ""; name; created_at = Unix.gettimeofday (); last_at = 0. }))
      [ "oasis"; "den-building"; "night-howls" ];
  (* presence nobody refreshed is gone *)
  Pulse.Schedule.every 10. ~name:"presence.sweep" (fun () ->
      let cutoff = Unix.gettimeofday () -. Presence.ttl in
      ignore (Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff])))

let () =
  Fennec.serve ~accounts:Fennec.Accounts.defaults
    ~on_start:(fun ~sw:_ ~sleep ~net:_ -> Who.sleep := sleep; setup ())
    [ main ]
