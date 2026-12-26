(* The browser bridge for the generated PWA registration: a Fur signal that flips when a NEW build's
   service worker is installed and waiting (the `fennec:sw-update` window event), and the
   user-confirmed apply (SKIP_WAITING + reload on controllerchange, both wired by the generated
   registration script). The UI's whole update flow is:
     if Fur.get (Pwa_client.update_available ()) then <button onClick=Pwa_client.apply_update>… *)

open Fur_js

let waiting : bool Fur.signal Lazy.t =
  lazy
    (let there_is = Fur.signal false in
     let (_ : unit -> unit) = listen window "fennec:sw-update" (fun _ -> Fur.set there_is true) in
     there_is)

let update_available () = Lazy.force waiting

(* swap to the waiting worker and reload — call only on user confirmation (a silent mid-session
   swap could mix bundle versions) *)
let apply_update () =
  let name = "__fennecApplyUpdate" in
  if Option.is_some (there (get window name)) then ignore (call window name [||])
