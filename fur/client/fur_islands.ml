(* The islands boot — the client half of {!Fur.Island}. A static page is plain HTML; this hydrates each
   <fur-island> marker on it in place, from the props JSON the server wrote, as its own reactive root.
   No router, no app shell: the rest of the page stays exactly the server's HTML. The generated islands
   bundle calls [start] with every island in web/components. *)
open Js_of_ocaml

let attr (el : Dom_html.element Js.t) name =
  Js.Opt.case (el##getAttribute (Js.string name)) (fun () -> "") Js.to_string

(* an island inside another island is hydrated by the outer one's root, never on its own *)
let rec inside_island (n : Dom.node Js.t) =
  Js.Opt.case n##.parentNode (fun () -> false) (fun p ->
      match Js.Opt.to_option (Dom.CoerceTo.element p) with
      | Some e when String.lowercase_ascii (Js.to_string e##.tagName) = "fur-island" -> true
      | _ -> inside_island p)

let warn msg = Console.console##warn (Js.string ("[fur islands] " ^ msg))

let hydrate (islands : Fur.Island.packed list) (el : Dom_html.element Js.t) =
  let name = attr el "data-island" in
  match List.find_opt (fun (Fur.Island.Packed t) -> Fur.Island.name t = name) islands with
  | None -> warn (name ^ ": no such island in this bundle, so it stays as the server has rendered it")
  | Some (Fur.Island.Packed t) -> (
    match Fur.Island.decode t (attr el "data-props") with
    | Ok props -> Fur_dom.hydrate_root el (fun () -> Fur.Island.view t props)
    | Error why -> warn (name ^ ": its props cannot be read (" ^ why ^ "), so it stays as the server has rendered it"))

let start (islands : Fur.Island.packed list) =
  Fur_client_data.install ();
  let markers = Dom_html.document##querySelectorAll (Js.string "fur-island") in
  for i = 0 to markers##.length - 1 do
    Js.Opt.iter (markers##item i) (fun el ->
        if not (inside_island (el :> Dom.node Js.t)) then hydrate islands el)
  done;
  Fur.Data.clear_seed ();
  Fur.flush_mounts ();
  (* the same app-agnostic "hydrated" signal as a full app boot, for e2e drivers *)
  Js.Unsafe.set Dom_html.window (Js.string "__fur_hydrated") Js._true
