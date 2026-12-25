(* What a component does with the page around it: timers, keys, scrolling, and the event that is being handled. A server renders
   once and handles none, so all of it is inert there (see {!Fur_platform}). *)

open Reactive
module Platform = Fur_platform

let every secs f = on_cleanup (Platform.set_interval secs f)
let after secs f = let (_cancel : unit -> unit) = Platform.set_timeout secs f in ()
let on_scroll f = on_cleanup (Platform.on_frame_scroll f)

(* a shortcut is a bare key pressed outside a field; Escape always counts, so a field can be left *)
let on_key f =
  on_cleanup
    (Platform.on_keydown (fun () ->
         let k = Platform.event_key () in
         if k = "Escape" || not (Platform.event_in_field () || Platform.event_chord ()) then f k))

(* ---- ambient current event ----
   Handlers stay [unit -> unit]; these accessors read the event being dispatched via
   the linked Platform (browser reads the live js_of_ocaml event; native returns safe
   defaults). During SSR no handler runs, so event code can't touch the server render. *)
let target_value = Platform.event_value      (* an input/textarea/select's current value *)
let target_checked = Platform.event_checked  (* a checkbox/radio's checked state *)
let key = Platform.event_key                  (* a keyboard event's key, e.g. "Enter" *)
let chord = Platform.event_chord               (* Ctrl, Cmd or Alt held during the current event *)
let prevent_default = Platform.event_prevent_default
let target_number = Platform.event_number    (* a numeric target property: scrollTop, selectionStart, … *)
let set_drag_data = Platform.event_drag_set
let drag_data = Platform.event_drag_get
