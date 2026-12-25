(* Browser platform: real js_of_ocaml implementations of the virtual interface. *)
open Js_of_ocaml

let target name =
  match !Fur_dispatch.cur with
  | None -> None
  | Some e -> (try Some (Js.Unsafe.get (Js.Unsafe.get e (Js.string "target")) (Js.string name)) with _ -> None)
let event_value () = match target "value" with Some v -> Js.to_string v | None -> ""
let event_checked () = match target "checked" with Some v -> Js.to_bool v | None -> false
let event_key () = match !Fur_dispatch.cur with
  | Some e -> (try Js.to_string (Js.Unsafe.get e (Js.string "key")) with _ -> "") | None -> ""
let event_number name =
  match target name with Some v -> (try Js.float_of_number (Js.Unsafe.coerce v) with _ -> 0.) | None -> 0.
let event_prevent_default () = match !Fur_dispatch.cur with
  | Some e -> (try ignore (Js.Unsafe.meth_call e "preventDefault" [||]) with _ -> ()) | None -> ()

let data_transfer () =
  match !Fur_dispatch.cur with
  | None -> None
  | Some e -> (try Js.Optdef.to_option (Js.Unsafe.get e (Js.string "dataTransfer")) with _ -> None)
let event_drag_set v =
  Option.iter
    (fun dt ->
      (try Js.Unsafe.set dt (Js.string "effectAllowed") (Js.string "move") with _ -> ());
      try ignore (Js.Unsafe.meth_call dt "setData" [| Js.Unsafe.inject (Js.string "text/plain"); Js.Unsafe.inject (Js.string v) |]) with _ -> ())
    (data_transfer ())
let event_drag_get () =
  match data_transfer () with
  | Some dt -> (try Js.to_string (Js.Unsafe.meth_call dt "getData" [| Js.Unsafe.inject (Js.string "text/plain") |]) with _ -> "")
  | None -> ""

let location_assign url =
  ignore (Js.Unsafe.meth_call (Js.Unsafe.get Dom_html.window (Js.string "location")) "assign" [| Js.Unsafe.inject (Js.string url) |])

let local_get k =
  Js.Optdef.case (Dom_html.window##.localStorage) (fun () -> None)
    (fun s -> Js.Opt.case (s##getItem (Js.string k)) (fun () -> None) (fun v -> Some (Js.to_string v)))
let local_set k v = Js.Optdef.iter (Dom_html.window##.localStorage) (fun s -> s##setItem (Js.string k) (Js.string v))
let local_remove k = Js.Optdef.iter (Dom_html.window##.localStorage) (fun s -> s##removeItem (Js.string k))

let on_keydown (f : unit -> unit) =
  let doc = Js.Unsafe.inject Dom_html.document in
  let h =
    Js.Unsafe.inject
      (Js.wrap_callback (fun e -> Fur_dispatch.set (Js.Unsafe.inject e); Fun.protect ~finally:Fur_dispatch.clear f))
  in
  ignore (Js.Unsafe.meth_call doc "addEventListener" [| Js.Unsafe.inject (Js.string "keydown"); h |]);
  fun () -> ignore (Js.Unsafe.meth_call doc "removeEventListener" [| Js.Unsafe.inject (Js.string "keydown"); h |])

let event_in_field () =
  match !Fur_dispatch.cur with
  | None -> false
  | Some e -> (
    try
      let t = Js.Unsafe.get e (Js.string "target") in
      let tag = String.uppercase_ascii (Js.to_string (Js.Unsafe.get t (Js.string "tagName"))) in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT" || Js.to_bool (Js.Unsafe.get t (Js.string "isContentEditable"))
    with _ -> false)

let event_chord () =
  match !Fur_dispatch.cur with
  | None -> false
  | Some e ->
    let on k = try Js.to_bool (Js.Unsafe.get e (Js.string k)) with _ -> false in
    on "ctrlKey" || on "metaKey" || on "altKey"

let focus sel =
  Js.Opt.iter (Dom_html.document##querySelector (Js.string sel)) (fun el ->
      (try ignore (Js.Unsafe.meth_call el "focus" [||]) with _ -> ());
      try ignore (Js.Unsafe.meth_call el "select" [||]) with _ -> ())

let scroll_to sel top =
  Js.Opt.iter (Dom_html.document##querySelector (Js.string sel)) (fun el ->
      Js.Unsafe.set el (Js.string "scrollTop") (Js.number_of_float top))

let push_state abs =
  ignore (Js.Unsafe.meth_call (Js.Unsafe.get Dom_html.window (Js.string "history"))
            "pushState" [| Js.Unsafe.inject Js.null; Js.Unsafe.inject (Js.string ""); Js.Unsafe.inject (Js.string abs) |])

(* microtask: batch an event handler's signal writes into one effect flush. queueMicrotask is
   universally available in browsers + Node; fall back to a resolved-Promise .then(), and as a
   last resort run synchronously (still correct, just unbatched). *)
let schedule (f : unit -> unit) =
  let cb = Js.Unsafe.inject (Js.wrap_callback f) in
  let g = Js.Unsafe.global in
  if Js.Optdef.test (Js.Unsafe.get g (Js.string "queueMicrotask")) then
    ignore (Js.Unsafe.fun_call (Js.Unsafe.get g (Js.string "queueMicrotask")) [| cb |])
  else if Js.Optdef.test (Js.Unsafe.get g (Js.string "Promise")) then
    let p = Js.Unsafe.meth_call (Js.Unsafe.get g (Js.string "Promise")) "resolve" [||] in
    ignore (Js.Unsafe.meth_call p "then" [| cb |])
  else f ()

(* per-request data context — one document, single-threaded, so a single global suffices *)
let _seed : (string, string) Hashtbl.t = Hashtbl.create 16
let _source : (string -> (string -> unit) -> unit) ref = ref (fun _ _ -> ())
let _locals : (string, Obj.t) Hashtbl.t = Hashtbl.create 4
let with_data_context f = f ()
let seed_table () = _seed
let data_source () = !_source
let set_data_source s = _source := s
let slot_get key = Hashtbl.find_opt _locals key
let slot_set key o = Hashtbl.replace _locals key o

(* a JS number IS an OCaml float under js_of_ocaml *)
let now () : float = Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global (Js.string "Date")) "now" [||] /. 1000.

let set_interval secs (f : unit -> unit) =
  let g = Js.Unsafe.global in
  let id =
    Js.Unsafe.fun_call (Js.Unsafe.get g (Js.string "setInterval"))
      [| Js.Unsafe.inject (Js.wrap_callback f); Js.Unsafe.inject (secs *. 1000.) |]
  in
  fun () -> ignore (Js.Unsafe.fun_call (Js.Unsafe.get g (Js.string "clearInterval")) [| Js.Unsafe.inject id |])

let set_timeout secs (f : unit -> unit) =
  let id = Dom_html.window##setTimeout (Js.wrap_callback f) (Js.number_of_float (secs *. 1000.)) in
  fun () -> Dom_html.window##clearTimeout id

(* scroll + resize, coalesced to one call per animation frame (a scroll fires far more often than
   the screen repaints); also once on the first frame, so a reader of the geometry starts right *)
let on_frame_scroll (f : unit -> unit) =
  let pending = ref None in
  let request () =
    if !pending = None then
      pending := Some (Dom_html.window##requestAnimationFrame (Js.wrap_callback (fun _ -> pending := None; f ())))
  in
  let listen ev = Dom_html.addEventListener Dom_html.window ev (Dom_html.handler (fun _ -> request (); Js._true)) Js._false in
  let ids = [ listen Dom_html.Event.scroll; listen Dom_html.Event.resize ] in
  request ();
  fun () ->
    List.iter Dom_html.removeEventListener ids;
    Option.iter (fun id -> Dom_html.window##cancelAnimationFrame id) !pending;
    pending := None

let rect sel =
  Js.Opt.case (Dom_html.document##querySelector (Js.string sel)) (fun () -> None) (fun el ->
      let r = el##getBoundingClientRect in
      let n v = Js.float_of_number v in
      Some (n r##.left, n r##.top, n r##.right -. n r##.left, n r##.bottom -. n r##.top))

let viewport () = (float Dom_html.window##.innerWidth, float Dom_html.window##.innerHeight)

let clipboard_write text (k : bool -> unit) =
  let value = Js.string text in
  (* the pre-Clipboard-API path: select an off-screen textarea and execCommand "copy"; focus returns
     to where it was *)
  let fallback () =
    let doc = Dom_html.document in
    let field = Dom_html.createTextarea doc and previous = doc##.activeElement in
    field##.value := value;
    field##.style##.position := Js.string "fixed";
    field##.style##.opacity := Js.string "0";
    Dom.appendChild doc##.body field;
    field##select;
    let ok = try Js.to_bool (Js.Unsafe.meth_call doc "execCommand" [| Js.Unsafe.inject (Js.string "copy") |]) with _ -> false in
    Dom.removeChild doc##.body field;
    Js.Opt.iter previous (fun el -> el##focus);
    k ok
  in
  let clipboard = Js.Unsafe.get Dom_html.window##.navigator (Js.string "clipboard") in
  if Js.Optdef.test clipboard then
    let p = Js.Unsafe.meth_call clipboard "writeText" [| Js.Unsafe.inject value |] in
    ignore
      (Js.Unsafe.meth_call p "then"
         [| Js.Unsafe.inject (Js.wrap_callback (fun _ -> k true)); Js.Unsafe.inject (Js.wrap_callback (fun _ -> fallback ())) |])
  else fallback ()

let save_image sel filename =
  Js.Opt.iter (Dom_html.document##querySelector (Js.string sel)) (fun el ->
      Js.Opt.iter (Dom_html.CoerceTo.img el) (fun img ->
          if Js.to_bool img##.complete && img##.naturalWidth > 0 then begin
            let canvas = Dom_html.createCanvas Dom_html.document in
            canvas##.width := img##.naturalWidth;
            canvas##.height := img##.naturalHeight;
            (canvas##getContext Dom_html._2d_)##drawImage img (Js.number_of_float 0.) (Js.number_of_float 0.);
            let a = Dom_html.createA Dom_html.document in
            a##setAttribute (Js.string "download") (Js.string filename);
            a##.href := canvas##toDataURL;
            a##click
          end))
