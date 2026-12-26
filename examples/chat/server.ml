(* Yipchat. All that is seen is in web/apps/den/. *)

module Pulse = Fennec.Pulse

(* It can be installed, and opens without a connection: with the rooms and the howls that were last seen, and it says so. *)
let pwa =
  Fennec.Pwa.v "Yipchat" ~theme_color:"#c25b34" ~background_color:"#fbf6ec"
    ~icons:[ Fennec.Pwa.icon ~sizes:"192x192" "/icon-192.png"; Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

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

let () = Fennec.serve ~on_start:setup [ Fennec.endpoint "web" ~pwa [ Routes.den ] ]
