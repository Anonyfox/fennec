(* The state of an app that works offline: "Offline", "Saving…", and "Update available". It is in the page of a PWA by itself (see
   [connect]), wears the CSS variables --fennec-chrome-bg, -fg and -font, and is hidden while everything is fine. *)

let style =
  "position:fixed;bottom:12px;left:50%;transform:translateX(-50%);z-index:99999;display:none;padding:6px 14px;border-radius:999px;\
   font:13px var(--fennec-chrome-font,system-ui);background:var(--fennec-chrome-bg,#111c);color:var(--fennec-chrome-fg,#fff);\
   backdrop-filter:blur(4px);cursor:default"

let words ~update ~pending (status : [ `Connected | `Connecting | `Waiting ]) =
  match status with
  | _ when update -> Some "Update available — tap to reload"
  | `Connected when pending > 0 -> Some (String.concat "" [ "Saving… ("; string_of_int pending; ")" ])
  | `Connected -> None
  | `Connecting -> Some "Connecting…"
  | `Waiting when pending > 0 -> Some (String.concat "" [ "Offline — "; string_of_int pending; " change(s) queued" ])
  | `Waiting -> Some "Offline"

let mount ~status ~pending =
  let open Fur_js in
  (* never a reason for the app itself to stop *)
  try
    let chip = call document "createElement" [| text "div" |] in
    set_attribute chip "class" "fennec-chrome";
    set_attribute chip "style" style;
    ignore (call (get document "body") "appendChild" [| chip |]);
    let update = ref false in
    let styled name value = set (get chip "style") name (text value) in
    let show () =
      let words = words ~update:!update ~pending:(Fur.get pending) (Fur.get status) in
      set chip "textContent" (text (Option.fold ~none:"" ~some:Fennec_texts.known words));
      styled "display" (if words = None then "none" else "block");
      styled "cursor" (if !update then "pointer" else "default")
    in
    let (_ : unit -> unit) = Fur.watch show in
    let (_ : unit -> unit) = listen window "fennec:sw-update" (fun _ -> update := true; show ()) in
    let (_ : unit -> unit) = listen chip "click" (fun _ -> if !update then ignore (call window "__fennecApplyUpdate" [||])) in
    ()
  with _ -> ()
