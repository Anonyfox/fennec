open Ppxlib

let usage = "write a limit as [@limit at_once, per_second], as in let%action[@limit 5, 1. /. 60.] report …: five at once, then one a minute, for each visitor"

let read attributes =
  List.find_map
    (fun { attr_name; attr_loc = loc; attr_payload } ->
      if attr_name.txt <> "limit" then None
      else
        match attr_payload with
        | PStr [ { pstr_desc = Pstr_eval ([%expr 0, [%e? _]], _); _ } ] ->
          Location.raise_errorf ~loc "fennec: a limit of 0 at once would let nobody do this. Without [@limit] everybody may, as often as they like"
        | PStr [ { pstr_desc = Pstr_eval ([%expr [%e? burst], [%e? per_second]], _); _ } ] -> Some (loc, burst, per_second)
        | _ -> Location.raise_errorf ~loc "fennec: %s" usage)
    attributes

let max_body attributes =
  List.find_map
    (fun { attr_name; attr_loc = loc; attr_payload } ->
      if attr_name.txt <> "max_body" then None
      else
        match attr_payload with
        | PStr [ { pstr_desc = Pstr_eval (bytes, _); _ } ] -> Some bytes
        | _ -> Location.raise_errorf ~loc "fennec: say how many bytes may come, as in let[@max_body 20 * 1024 * 1024] submit …. Without it that is 8 MB")
    attributes

let is_one a = a.attr_name.txt = "limit" || a.attr_name.txt = "max_body"
let without attributes = List.filter (fun a -> not (is_one a)) attributes

let refuse_elsewhere ~but str =
  let of_binding vb =
    match (Fur_ppx_rules.Tree.bound vb.pvb_pat, List.find_opt is_one vb.pvb_attributes) with
    | Some name, Some _ when List.mem name but -> ()
    | _, Some a -> Location.raise_errorf ~loc:a.attr_loc "fennec: nothing would keep to this. [@%s] stands at a `submit`, a `let%%action`, a method, or a `post` and its like" a.attr_name.txt
    | _ -> ()
  in
  List.iter (fun item -> match item.pstr_desc with Pstr_value (_, vbs) -> List.iter of_binding vbs | _ -> ()) str

(* no name that anybody could write *)
let of_ name = "limit of " ^ name

let take ?who name attributes =
  match read attributes with
  | None -> []
  | Some (loc, burst, per_second) -> [ [%stri let [%p Ast_builder.Default.pvar ~loc (of_ name)] = [%e match who with None -> [%expr Fennec.Who.limit] | Some who -> [%expr Fennec.Who.limit_of [%e who]]] ~burst:[%e burst] ~per_second:[%e per_second]] ]
