(* Yipchat. All that is seen is in web/apps/den/. *)

(* It can be installed, and opens without a connection: with the rooms and the howls that were last seen, and it says so. *)
let pwa =
  Fennec.Pwa.v "Yipchat" ~theme_color:"#c25b34" ~background_color:"#fbf6ec"
    ~icons:[ Fennec.Pwa.icon ~sizes:"192x192" "/icon-192.png"; Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

let () = Fennec.serve [ Fennec.endpoint "web" ~pwa [ Routes.den ] ]
